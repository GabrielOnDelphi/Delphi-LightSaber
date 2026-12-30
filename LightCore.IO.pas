UNIT LightCore.IO;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

   Super useful functions for file/folder/disk manipulation:
     - Copy files
     - File/Folder exists
     - Get special Windows folders (My Documents, etc)
     - Prompt user to select a file/folder
     - List specified files (*.jpg for ex) in a folder and all its sub-folders
     - Increment the numbers in a filename (good for incremental backups)
     - Append strings to file name
     - Read text from files to a string variable
     - Compare files
     - Merge files
     - Sort lines in a file
     - Drive manipulation (IsDiskInDrive, etc)
     - etc

    Cross-platform ready: stamped 2026.01
==============================================================================================================

  ALSO EXISTS IN DELPHI:
    procedure Vcl.FileCtrl.ProcessPath (FullFileName, Drive, DirPart, FilePart)    // Parses a file name into its constituent parts.
    procedure Vcl.FileCtrl.CutFirstDirectory(VAR S: TFileName)
    function  System.SysUtils.FileGetSymLinkTarget                                 // Reads the contents of a symbolic link. The result is returned in the symbolic link record given by SymLinkRec.

  ------------------------------------------------
  Maximum Path Length Limitation
    In the Windows API (with some exceptions), the maximum length for a path is MAX_PATH,
    which is defined as 260 characters. A local path is structured in the following order:
    drive letter, colon, backslash, name components separated by backslashes, and a terminating null character.
    Example: "D:\some 256-character-path-string<NUL>" -> 256

  Using long paths
    The Windows API has many functions that also have Unicode versions to permit an extended-length path
    for a maximum total path length of 32,767 characters.
    In order to name a path with a long name you need to use the magic \\?\ prefix, and use the Unicode version of the API.
    For example, "\\?\D:\very long path".
    WinApi.Windows.MAX_PATH is declared as MAX_PATH = 260;

  Relative paths
    Relative paths are always limited to a total of MAX_PATH characters.

  Enable Long Paths in Win10
    Starting in Windows 10.1607, MAX_PATH limitations have been removed from common Win32 file and directory functions.
    However, you must opt-in to the new behavior.

  From Microsoft documentation:
    https://stackoverflow.com/questions/6996711/how-to-create-directories-in-windows-with-path-length-greater-than-256/59641690#59641690

  IOUtils
    TFile.FCMinFileNameLen = 12.
    There is a problem in IOUtils. It cannot be used in conjunction with Max_Path.
    It uses InternalCheckDirPathParam all over the place!
    So, instead of using MAX_PATH we use MAXPATH declared below

    Details: https://stackoverflow.com/questions/44141996/tdirectory-getdirectoryroot-does-not-accept-paths-of-max-path-characters
  ------------------------------------------------

  SEE THIS FOR Mac OSX
     http://www.malcolmgroves.com/blog/?p=865

  TESTER:
     c:\Projects\Testers\UNC Tester\
==================================================================================================}

INTERFACE

USES
  {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
  {$IFDEF POSIX} Posix.Stdio, {$ENDIF}
  System.Generics.Collections,
  System.Generics.Defaults,
  System.Diagnostics,
  System.Math,
  System.Masks,
  System.Types,
  System.StrUtils,
  System.IOUtils,
  System.SysUtils,
  System.Classes;

CONST
  DigSubdirectories = TRUE;
  UseFullPath       = TRUE;
  {$IFDEF MSWINDOWS}
   MAXPATH= 260-12;
  {$ELSE}
   MAXPATH= 4095;
  {$ENDIF}

   { FILTERS }
   FilterTxt     = 'TXT file|*.TXT';
   FilterRtf     = 'RTF file|*.RTF';
   {}
   fltCsv        = '*.csv';
   FilterCsv     = 'CSV file|'+ fltCsv;
   {}
   FilterAllFiles= 'All files|*.*';                                 { See also Vcl.Consts.SDefaultFilter }
   {}
   fltIni        = '*.ini';
   FilterIni     = 'INI file|'+ fltIni;
   FilterTransl  = 'Translation file|'+ fltIni;
   {}
   FilterHtm     = 'HTM|*.htm';
   FilterHtml    = 'HTML|*.html';
   {}
   ctFltSounds   = 'Sound (Wav, mp3, midi, wma)|*.wav;*.mp3;*.mi*;*.au;*.wma';
   ctFltIcons    = 'Icons (*.ico)|*.ico';
   {}
   FilterApps    = 'Applications|*.exe';
   Executables   = '*.exe;*.cmd;*.bat;*.dll;*.ocx';

   { GRAPH FILTERS }
   // Also see this FMX function: TBitmapCodecManager.GetFileTypes.
   JPG           = '*.jpg;*.jpeg;*.jpe;*.jp;*.jfif';
   JPGFtl        = 'JPEG|'+ JPG;

   JPG2k         = '*.J2K;*.JPC;*.JP2';
   JPG2kFtl      = 'JPEG 2000|'+ JPG2k;

   JPGAll        = JPG+ ';'+ JPG2k;
   JPGAllFlt     = JPGFtl+ '|'+ JPG2kFtl;

   BmpType       = '*.BMP';   // Also you can use: GraphicExtension(TBitmap)
   BMPFtl        = 'Bitmaps|'+ BmpType;

   PNG           = '*.PNG';
   PNGFtl        = 'PNG|'+ PNG;

   GIF           = '*.GIF';
   GIFFtl        = 'GIF|'+ GIF;

   WebP          = '*.WEBP';
   WebPFtl       = 'WebP|'+ WebP;

   RainDrop      = '.RainDrop';

   XMF           = '*.EMF;*.WMF';
   XMFFtl        = 'Microsoft EMF/WMF|'+ XMF;

   AllImg        = JPG+ ';'+ JPG2k+ ';'+ BmpType+ ';'+ PNG+ ';'+ GIF+ ';'+ WebP;   { Must match every extension IsImage accepts }
   AllImgFlt     = 'Images|'+ AllImg;

   AllImgFltLong =  AllImgFlt+ '|'+ JPGFtl+ '|'+ JPG2kFtl+ '|'+ BMPFtl+ '|'+ PNGFtl+ '|'+ GIFFtl+ '|'+ WebPFtl+ '|'+ XMFFtl;



{--------------------------------------------------------------------------------------------------
   MULTIPLATFORM / LINUX PATHS
--------------------------------------------------------------------------------------------------}
 { Trail }
 function  TrailLinuxPathEx         (CONST Path: string): string;                                  { Adds / in front and at the end of the path }
 function  TrailLinuxPath           (CONST Path: string): string;                                  { Adds / at the end of the path }
 function  TrimLastLinuxSeparator   (CONST Path: string): string;

 { CONVERSION }
 function  Convert2LinuxPath        (CONST DosPath  : string): string;
 function  Convert2DosPath          (CONST LinuxPath: string): string;


{--------------------------------------------------------------------------------------------------
   EXISTS
--------------------------------------------------------------------------------------------------}
 function  IsFolder             (CONST FullPath: string): boolean;                                 { Tells if FullPath is a folder or file. THE FOLDER/FILE MUST EXISTS!!! }
 function  DirectoryExists      (CONST Directory: String; FollowLink: Boolean= TRUE): Boolean;     { Corectez un bug in functia 'DirectoryExists' care imi intoarce true pentru un folder care nu exista, de exemplu 'c:\Program Files\ '. Bug-ul apare cand calea se termina cu un caracter SPACE. }


{--------------------------------------------------------------------------------------------------
   VALIDITY
--------------------------------------------------------------------------------------------------}
 function  FileNameIsValid_     (CONST FileName: string): Boolean; deprecated 'Use System.IOUtils.TPath.HasValidFileNameChars instead.'
 function  PathNameIsValid      (CONST Path: string): Boolean;                                     { TPath.HasValidPathChars is bugged - Returns FALSE if the path contains invalid characters. Tells nothing about the existence of the folder }
 function  IsUnicode            (CONST Path: string): boolean;                                     { Returns True if this path seems to be UNICODE }
 function  PathHasValidColon    (const Path: string): Boolean;


{--------------------------------------------------------------------------------------------------
   UNC
--------------------------------------------------------------------------------------------------}
 function  GetPosAfterExtendedPrefix(CONST Path: string): Integer;


{--------------------------------------------------------------------------------------------------
   PROCESS PATH
--------------------------------------------------------------------------------------------------}
 function  ExtractLastFolder    (FullPath: string): string;                                        { exemplu pentru c:\windows\system intoarce doar 'system' }
 function  ExtractParentFolder  (CONST Folder: string): string;
 function  ExtractFirstFolder   (CONST Folder: string): string;                                    { For c:\1\2\3\ returns 1\.  From c:\1 it returns ''  }

 function  TrimLastFolder       (CONST DirPath: string): string;                                   { exemplu pentru c:\windows\system intoarce doar 'c:\windows\' }
 function  ExtractRelativePath_ (CONST FullPath, RelativeTo: string): string; deprecated 'Use System.SysUtils.ExtractRelativePath instead'                     { Returns truncated path, relative to 'RelativeTo'. Example:  ExtractRelativePath('c:\windows\system32\user32.dll', 'c:\windows') returns system32\user32.dll }

 function  ShortenFileName      (CONST FullPath: String; MaxLength: Integer= MAXPATH): string;     { Returns a valid path, but with shorter filename }
 function  CheckPathLength      (CONST FullPath: string; MaxLength: Integer= MAXPATH): Boolean;
 function  ExtendedLengthPath   (CONST Path: string): string;                                      { Returns Path in the \\?\ form when it is too long for a plain Win32 call; short, relative and prefixed paths come back unchanged. Use it at the call only; store and show the plain path }

 { Path delimiters }
 function  ForcePathDelimiters  (CONST Path, Delimiter: string; SetAtBegining, SetAtEnd: Boolean): string;  { Old name: UniversalPathDelimiters }
 function  Trail                (CONST Path: string): string;                                      { Replacement for includeTrailingPathDelimiter }

 //See also: System.SysUtils.SameFileName
 function  SameFolder(Path1, Path2: string): Boolean;                                              { Receives two folders. Ex:  C:\Test1\ and C:\teSt1 will return true }
 function  SameFolderFromFile(Path1, Path2: string): Boolean;                                      { Receives two partial or complete file names and compare their folders. Ex:  C:\Test1 and C:\teSt1\me.txt will return true }
 function  IsSubfolder(Path1: String; Path2: String): Boolean;
 function  PathIsInFolder(CONST Path, Folder: string; SameCounts: Boolean= FALSE): Boolean;       { TRUE when Path lies in Folder or below it. Unlike IsSubfolder, the order of the two matters }
 {$IFDEF MSWINDOWS}
 function  FolderAsOnDisk(CONST Folder: string): string;                                           { 'c:\program files\' -> 'C:\Program Files': the spelling of the disk, without the last backslash }
 {$ENDIF}

 { Short names for a list of folders. The result has the indexes of Folders }
 function  DistinctFolderNames(CONST Folders: TArray<string>): TArray<string>;                     { The last folder name of each folder, with parent folders in front where two names are equal. Folders holds no folder twice }
 function  FolderNamesOf      (CONST Folders: TArray<string>): TArray<string>;                     { DistinctFolderNames for any list: a folder that stands in it twice gets the same name twice, and '' stays '' }


{--------------------------------------------------------------------------------------------------
   CREATE FOLDERS
--------------------------------------------------------------------------------------------------}
 procedure ForceDirectoriesE    (CONST Folder: string);                                           { RAISES on failure, with the RTL's own exception carrying the Windows reason text. Use it for "I am about to write a file in here" }
 function  ForceDirectoriesB    (CONST Folder: string): Boolean;                                  { NEVER raises. TRUE = the folder is there now (created, or already existed). FALSE = it is not: empty or invalid path, path over MAX_PATH, missing or write-protected drive, no write permission. Unlike System.SysUtils.ForceDirectories it also answers correctly when another thread creates the same folder at the same moment }


{--------------------------------------------------------------------------------------------------
   FIX PATH
--------------------------------------------------------------------------------------------------}{ Old name:  RemoveInvalidPathChars  }
 function  CorrectFolder        (CONST Folder  : string; ReplaceWith: char= ' '): string;          { Folder is single folder. Example '\test\' }
 function  CorrectFilename      (CONST FileName: string; ReplaceWith: char= ' '): string;          { Correct invalid characters in a filename. FileName = File name without path }


{--------------------------------------------------------------------------------------------------
   TEXT RELATED
--------------------------------------------------------------------------------------------------}
 function  ShortenPath          (CONST LongPath: String; MaxChars: Integer): String;               { Also exists: FileCtrl.MinimizeName, DrawStringEllipsis }


{--------------------------------------------------------------------------------------------------
   SPECIAL FOLDERS
--------------------------------------------------------------------------------------------------}
 function  GetTempFolder         : string;
 function  GetMyDocuments        : string;                                                         { See this for macosx: http://www.malcolmgroves.com/blog/?p=865 }
 function  GetMyPictures         : string;

 function  GetHomePath: string;
 function  GetDocumentsPath: string;
 function  GetSharedDocumentsPath: string;
 function  GetMusicPath: string;
 function  GetMoviesPath: string;
 function  GetDownloadsPath: string;
 function  GetLibraryPath: string;
 function  GetCachePath: string;
 function  GetPublicPath: string;
 function  GetRandomFileName: string;
 function  GetTempFileName: string;


{--------------------------------------------------------------------------------------------------
   LIST FOLDER CONTENT
--------------------------------------------------------------------------------------------------}
TYPE
  EFolderPathTooLong = class(Exception);   { ListFilesOf refused a folder whose path has MAXPATH or more characters }

 function  ListDirectoriesOf  (CONST aFolder: string; CONST ReturnFullPath, DigSubdirectories: Boolean): TStringList;   { if DigSubdirectories is false, it will return only the top level directories, else it will return also the subdirectories of subdirectories. Returned folders are FullPath. Works also with Hidden/System folders }
 function  ListFilesAndFolderOf(CONST aFolder: string; CONST ReturnFullPath: Boolean): TStringList;
 function  ListFilesOf         (CONST aFolder, FileType: string; CONST ReturnFullPath, DigSubdirectories: Boolean; ExcludeFolders: TStrings= nil): TStringList;
 function  FolderIsEmpty       (CONST FolderName: string): Boolean;                               { Check if folder is empty }
 function  CountFilesInFolder  (CONST Path: string; CONST SearchSubFolders, CountHidden: Boolean): Cardinal;


{--------------------------------------------------------------------------------------------------
   FILE AUTO-NAME
--------------------------------------------------------------------------------------------------}
 function  GetTimestampFileName(CONST Folder, Prefix, Extension: string): string;
 function  IncrementFileNameEx  (CONST FileName: string; StartAt, NumberLength: Integer): string;  { Same sa IncrementFileName but it automatically adds a number if the file doesn't already ends with a number }
 function  IncrementFileName    (CONST FileName: string; AddDash: Boolean = false): string;        { Receives a file name that ends in a number. returns the same filename plus the number incremented with one. }
 function  MakeUniqueFileName   (CONST FileName: string): string;                                  { FileName itself, or 'name (2).ext', 'name (3).ext'... when that file exists already }
 function  MakeUniqueFolderName (CONST RootPath, FolderName: string): string;                      { Returns a unique path ended with a number. Old name:  Getnewfoldername }
 function  ChangeFilePath       (CONST FullFileName, NewPath: string): string;                     { Change file path to NewPath }
 function  AppendNumber2Filename(CONST FileName: string; StartAt, NumberLength: Integer): string;  { Add the number at the end of the filename. Example: AppendNumber2Filename('Log.txt', 1) will output 'Log1.txt' }
 function  FileEndsInNumber     (CONST FileName: string): Boolean;                                 { Returns true is the filename ends with a number. Example: MyFile02.txt returns TRUE }
 // function GetUniqueFileName: string;      //replaced by LightCore.GenerateUniqueString


{--------------------------------------------------------------------------------------------------
   CHANGE FILENAME
--------------------------------------------------------------------------------------------------}
 function  AppendToFileName    (CONST FileName, ApendedText: string): string;                      { Add a string between the name and the extension. Example: if I add the string ' backup' to the file 'Shell32.DLL' -> 'Shell32 backup.DLL' }
 function  AppendBeforeName    (CONST FullPath, ApendedText: string): string;                      { Add a string between the last directory separator and the beginning of the file name. Example: if I add the string ' backup' to the file 'c:\Shell32.DLL' -> 'c:\backup Shell32.DLL' -> 'c:\backup Shell32.DLL' -> 'c:\backup Shell32.DLL'. }
 function  ReplaceOnlyName     (CONST FileName, newName: string): string;                          { Replaces ONLY the name of a file (no extension) in a full path. Example: C:\Name.dll -> C:\NewName.dll }


{--------------------------------------------------------------------------------------------------
   EXTRACT FILENAME
--------------------------------------------------------------------------------------------------}
 function  RemoveDrive         (CONST FullPath: string): string;                                   { C:\MyDocuments\1.doc  ->  MyDocuments\1.doc }
 function  ExtractDrive        (CONST FullPath: string): string;                                   { C:\MyDocuments\1.doc  ->  C }
 function  ExtractFilePath     (CONST FullPath: string; AcceptInvalidPaths: Boolean= TRUE): string;{ Same as the old ExtractFilePath but uses the new GetDirectoryName function instead  }
 function  ExtractOnlyName     (CONST FileName: string): string;                                   { Extracts the name of a file. If the name is of type name+extension+extension, only the last extension will be removed. Use the new IOUtils library }


{--------------------------------------------------------------------------------------------------
   FILE EXTENSION
--------------------------------------------------------------------------------------------------}
 function  RemoveLastExtension (CONST FileName: string): string;                                   { Extrage numele fisierului din nume+extensie. Daca numele este de tipul nume+extensie+extensie, doar ultima extensie este eliminata }
 function  ForceExtension      (CONST FileName, Ext: string): string;                              { Makes sure that the 'FileName' file has the extension set to 'Ext'. The 'Ext' parameter should be like: '.txt' }
 function  ExtractFileExtUp    (CONST FileName: string): string;                                   { Case insensitive version }
 function  AppendFileExtension (CONST FileName, Ext: string): string;


{--------------------------------------------------------------------------------------------------
   FILE TYPE
--------------------------------------------------------------------------------------------------}
 function IsThisType    (CONST AFile, FileType: string) : Boolean;                                 { Returns true if the specified file is of the 'FileType' type }

 function IsVideo       (CONST AGraphFile: string) : Boolean;                                      { Video files supported by FFVCL (cFrameServerAVI) }
 function IsVideoGeneric(CONST AGraphFile: string) : Boolean;                                      { Generic video file detection. It doesn't mean I have support for all those files in my app }
 function IsGIF         (CONST AGraphFile: string) : Boolean;

 function IsJpg         (CONST AGraphFile: string) : Boolean;
 function IsJp2         (CONST AGraphFile: string) : Boolean;
 function IsBMP         (CONST AGraphFile: string) : Boolean;
 function IsWebP        (CONST AGraphFile: string) : Boolean;
 function IsPNG         (CONST AGraphFile: string) : Boolean;
 function IsWB1         (CONST AGraphFile: string) : Boolean;
 function IsWBC         (CONST AGraphFile: string) : Boolean;
 function IsICO         (CONST AGraphFile: string) : Boolean;
 function IsEMF         (CONST AGraphFile: string) : Boolean;
 function IsWMF         (CONST AGraphFile: string) : Boolean;
 function IsRainDrop    (CONST AGraphFile: string) : Boolean;

 function IsImage       (CONST AGraphFile: string) : Boolean;                                            { Returns TRUE if the file has a good/known extension and it can be converted to BMP }
 function IsImage2Bmp   (CONST AGraphFile: string) : Boolean;

 function IsText        (CONST FileName: string) : Boolean;
 function IsDocument    (CONST FileName: string) : Boolean;

 function IsDfm         (CONST FileName: string) : Boolean;
 function IsPas         (CONST FileName: string) : Boolean;
 function IsDpr         (CONST FileName: string) : Boolean;
 function IsDpk         (CONST FileName: string) : Boolean;
 function IsDelphi      (CONST FileName: string) : Boolean;
 function IsExec        (CONST FileName: string) : Boolean;

 function ExtensionToMimeType  (CONST FileName: string): string;   // Determines the MIME type of a file based on its extension
 function ExtensionFromMimeType(CONST MimeType: string): string;   // Determines the file extension based on a given MIME type


{--------------------------------------------------------------------------------------------------
   FILE BINARY COMPARE
--------------------------------------------------------------------------------------------------}
 function  CompareStreams     (A, B: TStream; BufferSize: Integer = 4096): Boolean;
 function  CompareFiles       (CONST FileA, FileB: TFileName; BufferSize: Integer = 4096): Boolean;


{--------------------------------------------------------------------------------------------------
   FILE MERGE
--------------------------------------------------------------------------------------------------}
 procedure CopyFileTop        (CONST SourceName, DestName: string; CopyBytes: Int64);                             { Copy only CopyBytes bytes from the begining of the file }
 procedure AppendTo           (CONST MasterFile, SegmentFile, Separator: string; SeparatorFirst: Boolean= TRUE);  { Append Segment to Master. Master must exists. }
 procedure MergeTwoFiles      (CONST InpFile1, InpFile2, OutputFile, Separator: string;                                    SeparatorFirst: Boolean= TRUE);            { Not an overload of MergeFiles: the compiler cannot tell the two apart (E2251) }
 function  MergeFiles         (CONST Folder, FileType,   OutputFile, Separator: string; DigSubdirectories: Boolean= FALSE; SeparatorFirst: Boolean= TRUE): Integer;


 { OTHERS }
 function  BytesFromFile     (CONST FileName: string): TBytes;                                     { Also when another program has the file open }
 function  BytesToFile       (CONST FileName: string; CONST Data: TBytes; CONST Overwrite: Boolean= TRUE): Boolean;
 {$IFDEF MSWINDOWS}
 procedure BytesToFileFlushed(CONST FileName: string; CONST Data: TBytes);                         { Returns only when the bytes are on the disk. Raises on every failure, a full disk too }
 {$ENDIF}
{System.IOUtils.TFile.Encrypt https://docwiki.embarcadero.com/Libraries/Alexandria/en/System.IOUtils.TFile.Encrypt - Encrypt a given file using the operating system-provided facilities.}


{--------------------------------------------------------------------------------------------------
   COPY/MOVE
--------------------------------------------------------------------------------------------------}
 {COPY FILES}
 function  CopyFile           (CONST SourceName, DestName: string): Boolean;
 function  FileCopyQuick      (CONST From_FullPath, To_DestFolder: string): boolean;     { in this function you don't have to provide the full path for the second parameter but only the destination folder }

 {MOVE FILES}
 function  FileMoveTo         (CONST From_FullPath, To_FullPath  : string; Overwrite: Boolean= FALSE): Boolean;     { Overwrite=FALSE: an existing target is not touched and the result is FALSE }
 function  FileMoveReplace    (CONST From_FullPath, To_FullPath  : string): Boolean;                              { Off Windows, FileMoveTo(Overwrite=TRUE) calls it. When the move fails, an existing To_FullPath stays as it was }
 function  FileMoveToDir      (CONST From_FullPath, To_DestFolder: string; Overwrite: Boolean= FALSE): Boolean;
 function  AtomicReplaceFile  (CONST TempName, FinalName: string): Boolean;     { Atomically swap an already-written TempName into FinalName — for crash-safe "write to temp then rename" saves. See body. }
 procedure AtomicReplaceFileEx(CONST TempName, FinalName: string);              { AtomicReplaceFile, but it raises EOSError with the reason of the system (Message, ErrorCode) when the swap failed }

 {FOLDERS}
 function  CopyFolder         (CONST FromFolder, ToFolder   : String; Overwrite: Boolean= True; CONST FileType: string= '*.*'): integer;          { copy a folder and all its files and subfolders }
 function  MoveFolderRel      (CONST FromFolder, ToRelFolder: string; Overwrite: Boolean= True): string;
 procedure MoveFolder         (CONST FromFolder, ToFolder   : String; SilentOverwrite: Boolean= True);
 function  MoveFolderSlow     (CONST FromFolder, ToFolder   : String; Overwrite: boolean): Integer; deprecated 'Use TDirectory.Move() instead.';


{--------------------------------------------------------------------------------------------------
   BACKUP
--------------------------------------------------------------------------------------------------}
 function BackupFileIncrement (CONST FileName: string; CONST DestFolder: string= ''; const NewExtension: string= '.bak'): string; { Creates a copy of this file in the new folder.  Automatically increments its name. Returns '' in case of copy failure }
 function BackupFileBak       (CONST FileName: string): Boolean;                                                            { Creates a copy of this file, and appends as file extension. Ex: File.txt -> File.txt.bak }
 function BackupFileDate      (CONST FileName: string;             TimeStamp: Boolean= TRUE; Overwrite: Boolean = TRUE): Boolean;  overload;     { Create a copy of the specified file in the same folder. The '_backup' string is attached at the end of the filename }
 function BackupFileDate      (CONST FileName, DestFolder: string; TimeStamp: Boolean= TRUE; Overwrite: Boolean = TRUE): Boolean;  overload;
 function BackupFileDated     (CONST FileName, DestFolder: string): string;                                                  { Copies the file to 'DestFolder\Name - 2026-01-31 235959.ext' and returns that name. Never overwrites. Raises on failure }
 {$IFDEF MSWINDOWS}
 procedure RecycleOldBackups  (CONST FileName, NewCopy: string; KeptCopies: Integer);                                       { Sends the oldest copies that BackupFileDated made of FileName to the Recycle Bin. NewCopy: the copy just made; it always stays, and counts }
 {$ENDIF}


{--------------------------------------------------------------------------------------------------
   DELETE
--------------------------------------------------------------------------------------------------}
TYPE
  EProtectedFolder = class(Exception);   { DeleteFolder, EmptyDirectory or CheckFolderDeletable refused a path. The reason is in the message }

 function  FolderDeleteRefusal(CONST Path: string): string;                                                  { Why DeleteFolder and EmptyDirectory refuse Path, or '' when they accept it. Deletes nothing }
 procedure CheckFolderDeletable(CONST Path: string);                                                         { Raises EProtectedFolder when FolderDeleteRefusal gives a reason }
 procedure EmptyDirectory     (CONST Path: string);                                                          { Delete all files in the specified folder, but don't delete the folder itself. It will search also in subfolders. Deletes for good: for the user's files use RecycleItemSilent / RecycleItemShell (LightCore.IO), which delete for good only on a drive with no Recycle Bin (DriveHasRecycleBin) }
 procedure DeleteFolder       (CONST Path: string);                                                          { Deletes for good: for the user's files use RecycleItemSilent / RecycleItemShell (LightCore.IO), which delete for good only on a drive with no Recycle Bin (DriveHasRecycleBin) }
 procedure RemoveEmptyFolders (CONST RootFolder: string);                                                    { Not tested! Delete all empty folders / sub-folders (any sub level) under the provided "rootFolder" }
 function  TryDeleteFile      (CONST FileName: string): Boolean;

 {$IFDEF MSWINDOWS}
 function  NoRecycleBinReason (CONST Path: string): string;                                                  { Why a delete of Path would not reach a Recycle Bin, or '' when it would. Only a drive letter of a fixed disk, not made by subst, passes. Deletes nothing }
 function  DriveHasRecycleBin (CONST Path: string): Boolean;                                                 { TRUE when NoRecycleBinReason gives no reason. Deletes nothing }
 function  RecycleItemRefusal (CONST ItemName: string): string; overload;                                     { Why RecycleItemShell / RecycleItemSilent refuse ItemName, or '' when they accept it. The drive is not checked: see DriveHasRecycleBin. Deletes nothing }
 function  RecycleItemRefusal (CONST ItemName: string; OUT PathList: string): string; overload;                { The same, and PathList receives the full paths in the form SHFileOperation.pFrom needs }
 function  RecycleItemShell   (CONST ItemName: string; OwnerWnd: HWND; CONST DeleteToRecycle, ShowConfirm, TotalSilence: Boolean): Boolean;   { Deletes ItemName to the Recycle Bin through SHFileOperation. OwnerWnd owns the Shell's dialogs and may be 0. The VCL form with the main window: RecycleItem (LightVcl.Common.IO) }
 function  RecycleItemSilent  (CONST ItemName: string; CONST DeleteToRecycle: Boolean= TRUE): Boolean;      { RecycleItemShell with no dialog ever (FOF_NO_UI). The form for library and console code }
 function  ReplaceFolderRefusal(CONST FromFolder, ToFolder: string): string;                                 { Why ReplaceFolder refuses the two folders, or '' when it accepts them. Changes nothing }
 procedure ReplaceFolder      (CONST FromFolder, ToFolder: string);                                          { FromFolder takes the place of the existing ToFolder. ToFolder is deleted, for good, only after the move succeeded. Raises on failure }
 function  IsReparseTagNameSurrogate(Tag: Cardinal): Boolean;                                                { TRUE for the tag of a junction, a symbolic link, a mounted folder (they stand for another entry); FALSE for a OneDrive placeholder. DeleteFolder and EmptyDirectory never enter such a link }
 {$ENDIF}

{--------------------------------------------------------------------------------------------------
   FILE SIZE
--------------------------------------------------------------------------------------------------}
 function  GetFileSize      (CONST FileName: string): Int64;
 function  GetFileSizeFormat(CONST FileName: string): string;                                     { Same as GetFileSize but returns the size in b/kb/mb/etc }
 function  GetFolderSize    (CONST Folder: string; CONST FileType: string= '*.*'; DigSubdirectories: Boolean= TRUE): Int64;


{--------------------------------------------------------------------------------------------------
   FILE ACCESS
--------------------------------------------------------------------------------------------------}
 {$IFDEF MSWINDOWS}
 function  FileIsLockedR        (CONST FileName: string): Boolean;
 function  FileIsLockedRW       (CONST FileName: string): Boolean;                    { Returns true if the file cannot be open for reading and writing } { old name: FileInUse }
 function  CanCreateFile        (CONST FileName: string): Boolean;                    { Tests if FileName can be created (or overwritten if it already exists). Existing files are NOT modified by the test. }
 function  OpenFileWaiting      (CONST FileName: string; WaitMs: Cardinal): THandleStream;    { Opens an existing file to read and write, and waits while another program holds it }

 function  CanWriteToFolder     (CONST Folder: string; const FileName: String = 'TempFile.Delete.Me'): Boolean;    { Tests folder write access by creating a temporary file. The temp file is auto-deleted on close. WARNING: If FileName already exists, it will be OVERWRITTEN and then DELETED! }
 {$ENDIF}


{--------------------------------------------------------------------------------------------------
   FILE TIME
--------------------------------------------------------------------------------------------------}
 function  ExtractTimeFromFileName (CONST FileName: string): TTime;                                { The time must be at the end of the file name. Example: 'MyPicture 20-00.jpg'. Returns 0 if the time could not be extracted. }
 function  DateToStr_IO            (CONST DateTime: TDateTime): string;                            { Original name: StrTimeToSeconds_unsafe }
 function  TimeToStr_IO            (CONST DateTime: TDateTime): string;
 function  DateTimeToStr_IO        (CONST DateTime: TDateTime): string;  overload;                 { Used to conver Date/Time to a string that is safe to use in a path. For example, instead of '2013/01/01' 15:32 it will return '2013-01-01 15,32' }
 function  DateTimeToStr_IO: string;                                     overload;


{--------------------------------------------------------------------------------------------------
   DRIVES
--------------------------------------------------------------------------------------------------}
 function  ExtractDriveLetter (CONST Path: string): char; deprecated  'Use IOUtils.TDirectory.GetDirectoryRoot instead.'   { Returns #0 for invalid or network paths. GetDirectoryRoot returns something like:  'C:\' }
 { Validity }
 function  ValidDriveLetter   (CONST Drive: Char): Boolean;                                        { Returns false if the drive letter is not in ['A'..'Z'] }
 {$IFDEF MSWINDOWS}
 function  IsDriveRoot        (CONST Folder: string): Boolean;                                     { TRUE for a whole drive or a whole network share. TRUE for an empty text too! }
 {$ENDIF}
 function  DriveProtected     (CONST Drive: Char): Boolean;                                        { Attempt to create temporary file on specified drive. If created, the temporary file is deleted. } {old name: IsDiskWriteProtected }
 { Convert }
 function  Drive2Byte         (CONST Drive: Char): Byte;                                           { Converts the drive letter to the number of that drive. Example drive "A:" is 1 and drive "C:" is 3 }
 function  Drive2Char         (CONST DriveNumber: Byte): Char;                                     { Converts the drive number to the letter of that drive. Example drive 1 is "A:" floppy }
 function  GetLogicalDrives: TStringDynArray;  inline;



IMPLEMENTATION

USES
  {$IFDEF MSWINDOWS} Winapi.ShellAPI, {$ENDIF}
  LightCore, LightCore.AppData;


{--------------------------------------------------------------------------------------------------
   LINUX
--------------------------------------------------------------------------------------------------}

{ Adds / in front and at the end of the path }
function TrailLinuxPathEx(CONST Path: string): string;
begin
 Result:= Path;
 if Path > '' then
  begin
    if FirstChar(Result) <> '/'
    then Result:= '/'+ Result;

    if LastChar(Result) <> '/'
    then Result:= Result+ '/';
  end;
end;


{ Adds / at the end of the path }
function TrailLinuxPath(CONST Path: string): string;
begin
 if (Path > '')
 AND (LastChar(Path) <> '/')
 then Result:= Path+ '/'
 else Result:= Path;
end;



function TrimLastLinuxSeparator(CONST Path: string): string;
begin
 if LastChar(Path) = '/'
 then Result:= LightCore.RemoveLastChar(Path)
 else Result:= Path;
end;


{ Converts DOS path to Linux path by replacing backslashes with forward slashes.
  Does not handle the drive letter (C:), only the path separators. }
function Convert2LinuxPath(CONST DosPath: string): string;
begin
  Result:= ReplaceCharF(DosPath, '\', '/');
end;



function Convert2DosPath(CONST LinuxPath: string): string;
begin
 Result:= ReplaceCharF(LinuxPath, '/', '\');
end;









{--------------------------------------------------------------------------------------------------
   FOLDER
--------------------------------------------------------------------------------------------------}

{ Returns True if this path uses the Windows extended-length path prefix (\\?\).
  These paths support paths longer than MAX_PATH (260 chars) in Windows.
  Misleading name kept for backward compat — POSIX paths never carry this prefix, so the function always returns FALSE outside Windows.
  See: https://docs.microsoft.com/en-us/windows/win32/fileio/maximum-file-path-limitation }
function IsUnicode(CONST Path: string): boolean;
begin
  {$IFDEF MSWINDOWS}
  Result:= TPath.IsExtendedPrefixed(Path);
  {$ELSE}
  Result:= FALSE;
  {$ENDIF}
end;


{ Returns True if FullPath is an EXISTING directory.
  Returns False if it's a file or doesn't exist.
  Works with UNC paths.
  See: stackoverflow.com/questions/63606215 }
function IsFolder(CONST FullPath: string): boolean;
begin
 Result:= DirectoryExists(FullPath);
end;


{ Appends the 'Delimiter' at the beginning and/or end of the Path if not already present.
  Works with UNC paths.
  Delimiter should be a single character string (e.g., '/' or '\'). }
function ForcePathDelimiters(CONST Path, Delimiter: string; SetAtBegining, SetAtEnd: Boolean): string;
begin
  if (Path = '') OR (Delimiter = '')
  then EXIT(Path);

  Result:= Path;

  if SetAtBegining AND (Result[1] <> Delimiter[1])
  then Result:= Delimiter + Result;

  if SetAtEnd AND (Result[Length(Result)] <> Delimiter[1])
  then Result:= Result + Delimiter;
end;


{ Works with UNC paths }
function Trail(CONST Path: string): string;
begin
 if Path= '' then EXIT('');      { I may encounter this when I do this:  ExtractLastFolder('c:\'). ExtractLastFolder will return '' }
 Result:= IncludeTrailingPathDelimiter(Path);
end;


{ Check if folder is empty }
function FolderIsEmpty(const FolderName: string): Boolean;
begin
 Result:= TDirectory.IsEmpty(FolderName);
end;


{ Ex: C:\Test1\ and C:\teSt1 will return true (Windows — case-insensitive FS).
  POSIX (Android, Linux, case-sensitive APFS): '/Test1/' and '/test1/' are DIFFERENT folders. }
function SameFolder(Path1, Path2: string): Boolean;
begin
 Path1:= Trail(Path1);
 Path2:= Trail(Path2);

 {$IFDEF MSWINDOWS}
 Result:= SameText(Path1, Path2);
 {$ELSE}
 Result:= Path1 = Path2;
 {$ENDIF}
end;


{ Receives two partial or complete file names and compare their folders.
  Ex:  C:\Test1 and C:\teSt1\me.txt will return true (Windows).
  POSIX: case-sensitive comparison — '/Test1' and '/test1/me.txt' return FALSE. }
function SameFolderFromFile(Path1, Path2: string): Boolean;
begin
 Result:= SameFolder(ExtractFilePath(Path1), ExtractFilePath(Path2));
end;


{ The order of the parameters does not matter: Path1 could be a subfolder or Path2 or the viceversa.
  POSIX: case-sensitive — '/Data' is NOT a subfolder of '/data/Files'.
  Equal paths return TRUE (a folder is considered a subfolder of itself).
  Separator-aware so 'C:\Foo' is NOT reported as a subfolder of 'C:\Foobar'. }
function IsSubfolder(Path1: String; Path2: String): Boolean;
begin
  if (Path1 = '') OR (Path2 = '') then EXIT(FALSE);

  {$IFDEF MSWINDOWS}
  Path1 := UpperCase(ExcludeTrailingPathDelimiter(Path1));
  Path2 := UpperCase(ExcludeTrailingPathDelimiter(Path2));
  {$ELSE}
  Path1 := ExcludeTrailingPathDelimiter(Path1);
  Path2 := ExcludeTrailingPathDelimiter(Path2);
  {$ENDIF}

  if Path1 = Path2 then EXIT(TRUE);                                    { equal paths }

  { Append PathDelim so 'C:\Foo' does not prefix-match 'C:\Foobar' }
  if Length(Path1) > Length(Path2)
  then Result := Pos(Path2 + PathDelim, Path1 + PathDelim) = 1         { Path2 is parent of Path1 }
  else Result := Pos(Path1 + PathDelim, Path2 + PathDelim) = 1;        { Path1 is parent of Path2 }
end;


{ The form in which PathIsInFolder compares: ExpandFileName turns 'C:/X', 'C:\X\' and 'C:\A\..\X' into 'C:\X'.
  A bare drive ('C:', '\\server\share') stays as written: ExpandFileName('C:') gives the current folder of drive C, not its root. }
function comparablePath(CONST Path: string): string;
begin
  Result:= ExcludeTrailingPathDelimiter(Trim(Path));
  if (Result <> '') AND NOT SameText(Result, ExtractFileDrive(Result))
  then Result:= ExcludeTrailingPathDelimiter(ExpandFileName(Result));
end;


{ TRUE when Path (a file or a folder) lies in Folder or below it.
  SameCounts: the answer when both are the same folder.
  Only the text is compared, the disk is not read: neither path must exist, and a junction is not followed.
  Slashes, '..' and a relative path are resolved first, so 'C:/X' holds 'C:\X\a.txt'.
  An empty Path or Folder gives FALSE, and so does a Folder that is only '\' or '/'.
  POSIX: case-sensitive. }
function PathIsInFolder(CONST Path, Folder: string; SameCounts: Boolean= FALSE): Boolean;
VAR P, F: string;
begin
  P:= comparablePath(Path);
  F:= comparablePath(Folder);
  if (P = '') OR (F = '') then EXIT(FALSE);

  {$IFDEF MSWINDOWS}
  Result:= AnsiStartsText(F + PathDelim, P) OR (SameCounts AND AnsiSameText(P, F));
  {$ELSE}
  Result:= StartsStr(F + PathDelim, P) OR (SameCounts AND (P = F));
  {$ENDIF}
end;


{$IFDEF MSWINDOWS}
{ Folder in the spelling of the disk: a capital drive letter, each folder name as Windows stores it, and a short name (PROGRA~1) as its long name.
  Forward slashes become backslashes, and the last backslash goes, except in 'C:\'.
  A part that does not exist keeps its spelling, and so do '.', '..' and a part with a wildcard.
  A network path keeps its spelling too, because a server that is off would hold the caller for seconds. }
function FolderAsOnDisk(CONST Folder: string): string;
VAR
  Parts: TArray<string>;
  Rec: TSearchRec;
  i: Integer;
begin
  Result:= ExcludeTrailingPathDelimiter(StringReplace(Trim(Folder), '/', '\', [rfReplaceAll]));
  if (Length(Result) < 2) OR (Result[2] <> ':') then EXIT;

  Parts := Result.Split(['\']);
  Result:= UpperCase(Copy(Parts[0], 1, 1)) + Copy(Parts[0], 2, MaxInt);
  for i:= 1 to High(Parts) do
   begin
    if (Parts[i] <> '.') AND (Parts[i] <> '..')                 { FindFirst gives another name for them }
    AND (LastDelimiter('*?', Parts[i]) = 0)                     { FindFirst gives the first file that fits }
    AND (FindFirst(Result + '\' + Parts[i], faAnyFile, Rec) = 0) then
     begin
      Parts[i]:= Rec.Name;
      System.SysUtils.FindClose(Rec);
     end;
    Result:= Result + '\' + Parts[i];
   end;

  if Length(Result) = 2
  then Result:= Result + '\';                                   { 'C:' would mean the current folder of drive C }
end;
{$ENDIF}


{ The last Levels folder names of Path ('Viewer\Source' for 2); the whole Path when it has not that many }
function folderTail(CONST Path: string; Levels: Integer): string;
VAR
  Whole, Above, Parent: string;
  i: Integer;
begin
  Whole:= ExcludeTrailingPathDelimiter(Path);
  Above:= Whole;
  for i:= 1 to Levels do
   begin
    Parent:= ExtractFileDir(Above);
    if (Parent = '') OR (Parent = Above) then EXIT(Path);
    Above:= Parent;
   end;
  Result:= Copy(Whole, Length(IncludeTrailingPathDelimiter(Above)) + 1, MaxInt);
end;


{ The last folder name of each folder.
  Two folders with the same last name (compared without case) get their parent folder in front ('Viewer\Source', 'Printer\Source'), and one more until the names differ.
  A folder with no parent left is given whole.
  The result has the indexes of Folders, which holds no folder twice: the same folder twice would be given whole (see FolderNamesOf).
  Only the text is used, the disk is not read. }
function DistinctFolderNames(CONST Folders: TArray<string>): TArray<string>;
VAR
  Levels: TArray<Integer>;      { How many folder names each result shows }
  Same: TArray<Boolean>;        { Another folder has the same name in this round }
  Longer: string;
  Changed: Boolean;
  i, j: Integer;
begin
  SetLength(Result, Length(Folders));
  SetLength(Levels, Length(Folders));
  for i:= 0 to High(Folders) do
   begin
    Levels[i]:= 1;
    Result[i]:= folderTail(Folders[i], 1);
   end;

  repeat
    { # Mark first, then change: every folder of a group of equal names gets longer in the same round }
    Same:= NIL;
    SetLength(Same, Length(Folders));
    for i:= 0 to High(Folders) do
      for j:= i + 1 to High(Folders) do
        if SameText(Result[i], Result[j]) then
         begin
          Same[i]:= TRUE;
          Same[j]:= TRUE;
         end;

    Changed:= FALSE;
    for i:= 0 to High(Folders) do
      if Same[i] then
       begin
        Inc(Levels[i]);
        Longer:= folderTail(Folders[i], Levels[i]);
        if Longer <> Result[i] then
         begin
          Result[i]:= Longer;
          Changed:= TRUE;
         end;
       end;
  until NOT Changed;            { No equal names, or none that can get longer }
end;


{ DistinctFolderNames for a list in which a folder can stand more than once: the same folder always gets the same name, and '' stays ''.
  Two folders are the same when their texts are equal (without case on Windows), so 'C:\X' and 'C:\X\' are two folders here. }
function FolderNamesOf(CONST Folders: TArray<string>): TArray<string>;
VAR
  Unique: TStringList;
  Names: TArray<string>;        { Same indexes as Unique }
  i: Integer;
begin
  SetLength(Result, Length(Folders));
  Unique:= TStringList.Create;
  TRY
    Unique.CaseSensitive:= {$IFDEF MSWINDOWS} FALSE {$ELSE} TRUE {$ENDIF};
    for i:= 0 to High(Folders) do
      if (Folders[i] <> '') AND (Unique.IndexOf(Folders[i]) < 0)
      then Unique.Add(Folders[i]);

    Names:= DistinctFolderNames(Unique.ToStringArray);
    for i:= 0 to High(Folders) do
      if Folders[i] <> ''
      then Result[i]:= Names[Unique.IndexOf(Folders[i])];
  FINALLY
    FreeAndNil(Unique);
  END;
end;


{ Returns a shortened path that fits within MaxLength characters.
  Shortens the filename portion while preserving the directory path and extension.

  WARNING: The caller must ensure the resulting filename has at least 1 character!
  If the path alone exceeds MaxLength, the result will be invalid.

  IMPORTANT: We cannot use TPath here because it cannot handle long file names.
  See: stackoverflow.com/questions/31427260

  Related functions:
    FileCtrl.MinimizeName                           - Shortens for pixel width
    LightVcl.Common.EllipsisText.DrawStringEllipsis - Visual ellipsis
    LightVcl.Common.EllipsisText.ShortenString      - General string shortening }
function ShortenFileName(CONST FullPath: String; MaxLength: Integer= MAXPATH): string;
VAR
   FilePath, ShortenedFileName: string;
   ResultedFileLength: Integer;
begin
  ResultedFileLength:= Length(FullPath);
  if ResultedFileLength > MaxLength
  then
   begin
    FilePath:= Trail(System.SysUtils.ExtractFilePath(FullPath));             { IMPORTANT! We cannot use TPath here because it cannot handle long file names }
    ResultedFileLength:= MaxLength - Length(FilePath) - Length(ExtractFileExt(FullPath));
    ShortenedFileName := system.COPY(FullPath, Length(FilePath)+ 1, ResultedFileLength);
    Result:= FilePath+ ShortenedFileName+ ExtractFileExt(FullPath);
   end
  else Result:= FullPath;
end;


{ Checks if the path length is within the allowed limit.
  Extended-prefixed paths (\\?\) are not restricted by MaxLength on Windows.
  On POSIX systems, checks the UTF-8 encoded byte length. }
function CheckPathLength(const FullPath: string; MaxLength: Integer= MAXPATH): Boolean;
begin
  {$IFDEF MSWINDOWS}
  { Extended-length paths (\\?\) bypass the MAX_PATH limit }
  Result:= TPath.IsExtendedPrefixed(FullPath) OR (Length(FullPath) < MaxLength);
  {$ENDIF MSWINDOWS}

  {$IFDEF POSIX}
  Result:= (Length(UTF8Encode(FullPath)) < MaxLength);
  {$ENDIF POSIX}
end;


function addExtendedPrefix(CONST Path: string): string; forward;


{ Returns Path in the extended-length form - \\?\C:\... or \\?\UNC\server\share\... - when it is long enough to hit
  the Win32 MAX_PATH limit, so that CreateFileW, GetFileAttributesExW, FindFirstFileW and the rest accept it.
  Pass the result straight to TFileStream or to a SysUtils routine (FileOpen, FileAge, FileGetDateTimeInfo, FindFirst,
  DeleteFile): they hand the string to the W API unchanged (System.SysUtils.pas, FileOpen: CreateFile(PChar(FileName), ...)).
  Keep the plain form for everything that is stored, compared or shown.

  Microsoft, https://learn.microsoft.com/en-us/windows/win32/fileio/maximum-file-path-limitation :
    "In the Windows API (with some exceptions discussed in the following paragraphs), the maximum length for a path is
     MAX_PATH, which is defined as 260 characters." - "To specify an extended-length path, use the "\\?\" prefix."
  The other way out, longPathAware in the application manifest, works only when the PC also has the LongPathsEnabled
  registry value set (same page), so a program cannot count on it.

  The threshold is MAXPATH (MAX_PATH - 12), the lowest limit on that page ("the directory name cannot exceed MAX_PATH
  minus 12"), so a folder path is covered too. Embarcadero's TFile.GetSize prefixes a long path the same way.

  Returned unchanged:
    - a path shorter than MAXPATH;
    - a path that already starts with \\?\ or \\.\ ;
    - a relative path, including "C:name": "you cannot use the "\\?\" prefix with a relative path" (same page).
  The \\?\ form switches off the path parsing of Windows, so '/' is turned into '\' here, and the path must not hold
  "." or ".." components. A path that came from a directory listing never does.
  Not Windows: Path unchanged, there is no MAX_PATH limit to work around. }
function ExtendedLengthPath(CONST Path: string): string;
begin
  if Length(Path) < MAXPATH
  then Result:= Path
  else Result:= addExtendedPrefix(Path);
end;


{ The \\?\ form of an absolute path, whatever its length. The rules: ExtendedLengthPath above.
  ListFilesOf walks a folder tree in this form, because a subfolder deep inside can pass MAX_PATH. }
function addExtendedPrefix(CONST Path: string): string;
begin
  {$IFDEF MSWINDOWS}
  if (Length(Path) < 3)
  OR TPath.IsExtendedPrefixed(Path)
  then EXIT(Path);

  { \\server\share\... -> \\?\UNC\server\share\... }
  if ((Path[1] = '\') OR (Path[1] = '/'))
  AND ((Path[2] = '\') OR (Path[2] = '/'))
  then EXIT('\\?\UNC\'+ StringReplace(Copy(Path, 3, MaxInt), '/', '\', [rfReplaceAll]));

  { C:\... -> \\?\C:\... }
  if CharInSet(Path[1], ['A'..'Z', 'a'..'z'])
  AND (Path[2] = ':')
  AND ((Path[3] = '\') OR (Path[3] = '/'))
  then EXIT('\\?\'+ StringReplace(Path, '/', '\', [rfReplaceAll]));

  Result:= Path;   { relative }
  {$ELSE}
  Result:= Path;
  {$ENDIF MSWINDOWS}
end;


{--------------------------------------------------------------------------------------------------
   Validates that a path doesn't contain illegal colon characters beyond the drive letter.
   A colon is only valid as the second character of a drive specification (e.g., 'C:\').
   Additional colons in the path (e.g., 'C:\folder:name') are invalid on Windows.

   Handles extended path prefixes ('\\?\' and '\\?\UNC\') correctly.

   Returns: True if path has valid colon usage, False if extra colons found.
   Note: Copied from System.IOUtils.TPath.HasPathValidColon (which is private).
--------------------------------------------------------------------------------------------------}
function PathHasValidColon(const Path: string): Boolean;
VAR
  StartIdx: Integer;
begin
  Result:= True;
  if Trim(Path) <> ''
  then
    begin
      StartIdx:= GetPosAfterExtendedPrefix(Path);
      if TPath.IsDriveRooted(Path)
      then Inc(StartIdx, 2);  { Skip past drive letter and colon }

      Result:= PosEx(TPath.VolumeSeparatorChar, Path, StartIdx) = 0;
    end;
end;


{--------------------------------------------------------------------------------------------------
   Determines the starting index of the actual path after any Windows extended path prefix.

   Windows extended path prefixes:
     '\\?\'     - Extended prefix for local paths (bypasses MAX_PATH limit)
     '\\?\UNC\' - Extended prefix for UNC/network paths

   Returns:
     1 for paths without prefix         ('C:\Folder\file.txt' -> 1)
     5 for extended local paths         ('\\?\C:\Folder\file.txt' -> 5, points to 'C:\...')
     9 for extended UNC paths           ('\\?\UNC\Server\Share' -> 9, points to 'Server\...')

   Used by PathHasValidColon to correctly validate paths with extended prefixes.
--------------------------------------------------------------------------------------------------}
function GetPosAfterExtendedPrefix(const Path: string): Integer;
CONST
  ExtendedPrefix: string = '\\?\';
  ExtendedUNCPrefix: string = '\\?\UNC\';
VAR
  Prefix: TPathPrefixType;
begin
  Prefix:= TPath.GetExtendedPrefix(Path);
  case Prefix of
    TPathPrefixType.pptNoPrefix    : Result:= 1;
    TPathPrefixType.pptExtended    : Result:= Length(ExtendedPrefix) + 1;
    TPathPrefixType.pptExtendedUNC : Result:= Length(ExtendedUNCPrefix) + 1;
  else
    Result:= 1;
  end;
end;








{--------------------------------------------------------------------------------------------------
   FOLDER VALIDITY
   Works with UNC paths
   Correct invalid characters in a path. Path = path with filename, like: c:\my docs\MyFile.txt
--------------------------------------------------------------------------------------------------}
function CorrectFolder(CONST Folder: string; ReplaceWith: Char): string;                                                                                                     { Old name: CorrectPath, RemoveInvalidPathChars }
VAR i: Integer;
    InvalidChars: TCharArray;
begin
 {TODO: Make it work with UNC paths! }
 InvalidChars := TPath.GetInvalidPathChars;
 Result:= Folder;
 for i:= 1 to Length(Result) DO
   if (Result[i] < ' ') or CharInArray(Result[i], InvalidChars)
   then Result[i]:= ReplaceWith;
end;


{
  Returns FALSE if the path is too short or contains invalid characters.
  Tells nothing about the existence of the folder.
  Note: TPath.HasValidPathChars is bugged. https://stackoverflow.com/questions/45346525/why-tpath-hasvalidpathchars-accepts-as-valid-char-in-a-path/45346869#45346869
}
function PathNameIsValid(CONST Path: string): Boolean;
begin
 {ToDo: Accept UNC paths like: \??\Windows. For this check for the \?? patern }
 Result:= (Path <> '') AND TPath.HasValidPathChars(Path, FALSE);
end;


{ DOESN'T WORK WITH UNC PATHS !!!!!!!!!
  Deprecated 'Use System.IOUtils.TPath.HasValidFileNameChars instead.'
  HasValidFileNameChars only work with file names, not also with full paths. }
function FileNameIsValid_(CONST FileName: string): Boolean;
VAR i, Spaces: Integer;
    InvalidChars: TCharArray;
begin
 InvalidChars := TPath.GetInvalidFileNameChars;
 if Length(FileName) > 0
 then Result:= TRUE
 else EXIT(FALSE);

 { File name cannot contain only spaces }
 Spaces:= 0;
 for i := 1 to Length(FileName) DO
    if FileName[i]= ' '
    then Inc(Spaces)
    else break;
 if Spaces= Length(FileName)
 then EXIT(FALSE);

 { Check invalid chars }
 for i := 1 to Length(FileName) DO
   if CharInArray(FileName[i], InvalidChars)
   OR (Ord(FileName[i]) < 32)
   then EXIT(FALSE);
end;






{--------------------------------------------------------------------------------------------------
   FOLDER EXISTENCE
--------------------------------------------------------------------------------------------------}

{  This corrects a bug in the original 'DirectoryExists' which returns true for a folder that does not exist.
   The bug appears when the path ends with a SPACE. Exemple: 'c:\Program Files\ '
   Works with UNC paths! }
function DirectoryExists(CONST Directory: String; FollowLink: Boolean= TRUE): Boolean;
begin
  Result:= System.SysUtils.DirectoryExists(Directory, FollowLink)
  {$IFDEF MSWINDOWS}
       AND (LastChar(Directory)<> ' ')                                                              { Don't accept Space at the end of a path (after the backslash) }
  {$ENDIF}
end;






{--------------------------------------------------------------------------------------------------
   CREATE FOLDER

   Creates the specified folder plus every missing parent folder above it. Works with UNC paths.

   NEVER raises. The result is the whole answer:
     TRUE  = the folder is there now (we created it, or it already existed).
     FALSE = it is not. Empty path, invalid characters, path over MAX_PATH, missing drive, write-protected drive, no write permission - every one of them returns FALSE.

   The ReadOnly attribute on a FOLDER does not stop Windows from creating children inside it, so a ReadOnly parent still returns TRUE.
   A write-protected DRIVE returns FALSE.

   Why the result of System.SysUtils.ForceDirectories is thrown away:
     its last line is  Result:= ForceDirectories(ExtractFilePath(Dir)) AND CreateDir(Dir).
     When another thread creates the folder between that routine's own existence check and its CreateDir call, CreateDir fails and the RTL answers FALSE for a folder that DOES exist.
     Asking the file system afterwards is the only answer immune to that race, and BioniX depends on it: several background threads create thumbnail shard folders.

   DirectoryExists below is the one declared in THIS unit, not the RTL one.
   It additionally rejects a path ending in a space, so ForceDirectoriesB('c:\test ') answers FALSE even though Windows silently created 'c:\test'.
   That is the correct answer: the caller did not get the folder it asked for.
--------------------------------------------------------------------------------------------------}
function ForceDirectoriesB(CONST Folder: string): Boolean;
VAR Full: string;
begin
  { System.SysUtils.ForceDirectories RAISES on an empty string. It also reaches that raise from a relative path ('Output'): it calls itself
    with ExtractFilePath(Dir), which is '' there. Expanding a path that has no drive is what lets us promise never to raise. }
  if Folder = ''
  then EXIT(FALSE);
  Full:= Folder;
  if ExtractFileDrive(Folder) = ''
  then Full:= ExpandFileName(Folder);
  if Full = ''                                 { Windows expands a path made only of spaces to '' }
  then EXIT(FALSE);

  System.SysUtils.ForceDirectories(Full);      { Result deliberately ignored - see the race described above }
  Result:= DirectoryExists(Folder);
end;


{--------------------------------------------------------------------------------------------------
   The raising twin of ForceDirectoriesB.
   Same job, opposite way of reporting a failure: it returns nothing and raises instead - and the exception carries the Windows reason text.
   A thin wrapper around TDirectory.CreateDirectory.

   Use it for "I am about to write a file in here", where carrying on after a failure is pointless.
   Use ForceDirectoriesB when the caller wants to decide what to do next.

   What it raises (all of these come out of TDirectory.CreateDirectory):
     EInOutArgumentException     - path is empty, or holds characters invalid in a path
     EPathTooLongException       - path is longer than MAX_PATH
     EDirectoryNotFoundException - the drive does not exist
     EInOutError                 - anything else. Message = SysErrorMessage(GetLastError)
--------------------------------------------------------------------------------------------------}
procedure ForceDirectoriesE(CONST Folder: string);
begin
  TDirectory.CreateDirectory(Folder);
end;




{--------------------------------------------------------------------------------------------------
   DETECT FILE TYPE
--------------------------------------------------------------------------------------------------}

{ Returns true if the specified file is of the 'FileType' type.
  Example: Check if a file is BMP:
           IsThisType('c:\Test.bMP', 'BmP') will return true }
function IsThisType(CONST AFile, FileType: string) : Boolean;
VAR sExtension: string;
begin
  sExtension:= ExtractFileExt(AFile);
  Result:= SameText(sExtension, '.'+FileType)
end;


{ TRUE if FileName has one of these extensions. Write them in uppercase, with the dot.
  Not MatchStr: it compares by the language rules of Windows, which ignore invisible characters such as U+200E. }
function hasExtension(CONST FileName: string; CONST Extensions: array of string): Boolean;
VAR FileExt, Extension: string;
begin
  FileExt:= ExtractFileExtUp(FileName);
  for Extension in Extensions do
    if FileExt = Extension then EXIT(TRUE);
  Result:= FALSE;
end;


{ Video files supported by FFVCL (cFrameServerAVI) }
function IsVideo(CONST AGraphFile: string): Boolean;
begin
  Result:= hasExtension(AGraphFile,
    ['.AVI', '.MKV', '.MPEG', '.MP4', '.MP', '.MPG', '.WMV', '.VOB', '.ASF', '.OGM', '.AVS',
     '.MOV', '.3GP', '.RM', '.RMVB', '.NSV', '.TP', '.TS', '.FLV', '.DAT', '.AVM']);
end;


{ Generic video file detection. It doesn't mean I have support for all those files in my app }
function IsVideoGeneric(CONST AGraphFile: string): Boolean;
begin
  Result:= hasExtension(AGraphFile, [
    { GLOBAL }      '.AVI', '.MKV', '.DIVX', '.VOB',
    { MOTION PICT } '.MPG', '.MPEG', '.MP4', '.MP2', '.MP', '.M4P',
    { MS }          '.ASF', '.WMA', '.WM', '.ASX', '.WMV', '.WVX', '.WMX', '.WPL', '.WMD', '.IVF', '.WAX', '.M1V', '.DRV-MS',
    { WEB }         '.WEBM', '.F4V', '.FLV',
    { MAC }         '.OGV', '.QT', '.MOV', '.RM',
    { MOBILE }      '.AMV', '.3GP', '.NSV',
    { others }      '.AVM', '.AVS', '.DAT', '.RP', '.OGM', '.RMVB', '.TS']);
end;


function IsGIF(CONST AGraphFile: string): Boolean;
begin
  Result:= ExtractFileExtUp(AGraphFile)= '.GIF';
end;


function IsJpg(CONST AGraphFile: string): Boolean;
VAR sExtension: string;
begin
  sExtension:= ExtractFileExtUp(AGraphFile);
  Result:= (sExtension= '.JPG') OR (sExtension= '.JPEG') OR (sExtension= '.JPE') OR (sExtension= '.JFIF') OR (sExtension= '.JP');
end;


function IsJp2(CONST AGraphFile: string): Boolean;
VAR sExtension: string;
begin
  sExtension:= ExtractFileExtUp(AGraphFile);
  Result:= (sExtension= '.J2K') OR (sExtension= '.JPC') OR (sExtension= '.JP2')
end;


function IsBMP(CONST AGraphFile: string): Boolean;
begin
  Result:= ExtractFileExtUp(AGraphFile)= '.BMP';
end;


function IsWB1(CONST AGraphFile: string): Boolean;
begin
  Result:= ExtractFileExtUp(AGraphFile)= '.WB1';
end;


function IsWBC(CONST AGraphFile: string): Boolean;
begin
  Result:= ExtractFileExtUp(AGraphFile)= '.WBC';
end;


function IsRainDrop(CONST AGraphFile: string): Boolean;
begin
  Result:= SameText(ExtractFileExt(AGraphFile), RainDrop);
end;


function IsPNG(CONST AGraphFile: string): Boolean;
begin
  Result:= ExtractFileExtUp(AGraphFile)= '.PNG';
end;


function IsICO(CONST AGraphFile: string): Boolean;
begin
  Result:= ExtractFileExtUp(AGraphFile)= '.ICO';
end;


function IsEMF(CONST AGraphFile: string): Boolean;
begin
  Result:= ExtractFileExtUp(AGraphFile)= '.EMF';
end;


function IsWMF(CONST AGraphFile: string): Boolean;
begin
  Result:= ExtractFileExtUp(AGraphFile)= '.WMF';
end;


function IsWebP(CONST AGraphFile: string): Boolean;
begin
  Result:= ExtractFileExtUp(AGraphFile)= '.WEBP';
end;


function IsImage(CONST AGraphFile: string): Boolean;
begin
  Result:=
     IsJpg(AGraphFile)
  OR IsJp2(AGraphFile)
  OR IsBMP(AGraphFile)
  OR IsGIF(AGraphFile)
  OR IsPNG(AGraphFile)
  OR IsWebP(AGraphFile);
end;


{ Returns TRUE if the file has a known extension and it can be converted to BMP }
function IsImage2Bmp(CONST AGraphFile: string): Boolean;
begin
  Result:=
     IsImage(AGraphFile)
  OR IsEMF(AGraphFile)
  OR IsWMF(AGraphFile)
  OR IsICO(AGraphFile);
end;



{ Determines the MIME type based on file extension.
  Returns 'application/octet-stream' for unknown extensions. }
function ExtensionToMimeType(const FileName: string): string;
VAR
  Ext: string;
begin
  Ext:= LowerCase(ExtractFileExt(FileName));

  if Ext = '.txt'  then Result:= 'text/plain'   else
  if Ext = '.md'   then Result:= 'text/markdown' else
  if Ext = '.pdf'  then Result:= 'application/pdf' else
  if Ext = '.png'  then Result:= 'image/png' else
  if Ext = '.gif'  then Result:= 'image/gif' else
  if Ext = '.webp' then Result:= 'image/webp' else
  if (Ext = '.jpg') OR (Ext = '.jpeg') OR (Ext = '.jpe') OR (Ext = '.jfif')
  then Result:= 'image/jpeg'
  else Result:= 'application/octet-stream';
end;


function ExtensionFromMimeType(const MimeType: string): string;
begin
  if MimeType = 'text/plain'      then Result := '.txt' else
  if MimeType = 'text/markdown'   then Result := '.md' else
  if MimeType = 'application/pdf' then Result := '.pdf' else
  if MimeType = 'image/jpeg'      then Result := '.jpg' else
  if MimeType = 'image/png'       then Result := '.png' else
  if MimeType = 'image/gif'       then Result := '.gif' else
  if MimeType = 'image/webp'      then Result := '.webp'
  else Result := '';
end;



function IsExec(CONST FileName: string) : Boolean;
VAR Ext: string;
begin
  Ext:= ExtractFileExtUp(FileName);
  Result:=
    (Ext = '.BAT') OR
    (Ext = '.CMD') OR
    (Ext = '.COM') OR
    (Ext = '.CPL') OR
    (Ext = '.DLL') OR
    (Ext = '.EXE') OR
    (Ext = '.JAR') OR
    (Ext = '.MSI') OR
    (Ext = '.MSP') OR
    (Ext = '.PIF') OR
    (Ext = '.PS1') OR   // A Windows PowerShell script. Runs PowerShell commands in the order specified in the file.
    (Ext = '.PS2') OR   // A Windows PowerShell script. Runs PowerShell commands in the order specified in the file
    (Ext = '.SCR') OR
    (Ext = '.VBE') OR
    (Ext = '.WS')  OR
    (Ext = '.WSF') OR
    (Ext = '.WSC') OR   //Windows Script Component and Windows Script Host control files. Used along with with Windows Script files.
    (Ext = '.WSH') OR   //Windows Script Component and Windows Script Host control files. Used along with with Windows Script files.
    (Ext = '.VBS') OR
    {$IFDEF ANDROID}
    (Ext = '.SO')  OR   // Android shared library
    (Ext = '.APK') OR   // Android package
    (Ext = '.DEX') OR   // Dalvik executable
    {$ENDIF}
    {$IFDEF MACOS}
    (Ext = '.APP') OR   // macOS app bundle
    (Ext = '.DYLIB') OR // macOS dynamic library
    {$ENDIF}
    {$IFDEF LINUX}
    (Ext = '.SH')  OR   // Shell script
    (Ext = '.RUN') OR   // Linux installer
    {$ENDIF}
    FALSE;
end;



// TEXT

function IsText(CONST FileName  : string) : Boolean;
begin
  Result:= (ExtractFileExtUp(FileName)= '.TXT') OR
           (ExtractFileExtUp(FileName)= '.MD');
end;


function IsDocument(CONST FileName  : string) : Boolean;
begin
  Result:= (ExtractFileExtUp(FileName)= '.PDF') OR
           (ExtractFileExtUp(FileName)= '.RTF') OR
           (ExtractFileExtUp(FileName)= '.DOC') OR
           (ExtractFileExtUp(FileName)= '.DOCX');
end;



// DELPHI

function IsPas(CONST FileName: string) : Boolean;
begin
  Result:= ExtractFileExtUp(FileName)= '.PAS';
end;


function IsDfm(CONST FileName: string) : Boolean;
begin
  Result:= ExtractFileExtUp(FileName)= '.DFM';
end;


function IsDpr(CONST FileName: string) : Boolean;
begin
  Result:= ExtractFileExtUp(FileName)= '.DPR';
end;


function IsDpk(CONST FileName: string) : Boolean;
begin
  Result:= ExtractFileExtUp(FileName)= '.DPK';
end;


function IsDelphi(CONST FileName: string) : Boolean;
begin
  Result:= IsPas(FileName)
        OR IsDpk(FileName)
        OR IsDpr(FileName);
end;







{--------------------------------------------------------------------------------------------------
   FILE
--------------------------------------------------------------------------------------------------}

{ Example: ChangeFilePath (c:\test\1.txt, d:\data) will return 'd:\data\1.txt'
  Works with UNC paths. }
function ChangeFilePath(CONST FullFileName, NewPath: string): string;
begin
  Result:= ExtractFileName(FullFileName);
  Result:= Trail(NewPath)+ Result;
end;


{ Inserts a string between name and ext.
  Ex: AppendBeforeName('Shell32.DLL', 'Backup ')  -->  'Backup Shell32.DLL'
  Works with UNC paths. }
function AppendBeforeName(CONST FullPath, ApendedText: string): string;
begin
  Result:= ExtractFilePath (FullPath)+
           ApendedText+
           ExtractFileName (FullPath);
end;


{ ReplaceExtension
  Makes sure that the 'FileName' file has indicated extension.
  If file already has an extension, it is replaced by the indicated one, if not, the new extension is added.
  If the file is called file.tar.gz, only GZ will be replaced.

  Compared to System.SysUtils.ChangeFileExt():
    1. The 'Ext' parameter may contain the dot, or not: '.txt' or 'txt'.
    2. ChangeFileExt accepts Ext to be empty which is not ok! }
function ForceExtension(CONST FileName, Ext: string): string;
begin
  if Ext = '' then RAISE Exception.Create('ForceExtension - No extension provided!');

  { Append new extension }
  Result:= ExtractFilePath(FileName)+ ExtractOnlyName(FileName);
  if Ext[1] = '.'
  then Result:= Result+ Ext
  else Result:= Result+ '.'+Ext;
end;


{ Replaces the old System.SysUtils.ExtractFileDir
  If AcceptInvalidPaths= True, it will not raise an exception when the path is empty or has invalid chars }
function ExtractFilePath(CONST FullPath: string; AcceptInvalidPaths: Boolean= TRUE): string;
CONST
  RtlPathLimit = 260;   { TPath.GetDirectoryName raises EPathTooLongException from this length on Windows before 10.0.14393 (TPath.CheckPathLength). On POSIX it raises from MAX_PATH (1024 or more) UTF-8 bytes, which 259 UTF-16 chars never reach }
VAR
  Trimmed: string;
begin
  if (FullPath > '')
  AND PathNameIsValid(FullPath)
  then
    if Length(FullPath) >= RtlPathLimit
    then
      begin
        { The cut of TPath.DoGetDirectoryName for a path whose last separator is not part of its root }
        Trimmed:= Trim(FullPath);
        Result:= Trail(Copy(Trimmed, 1, LastDelimiter({$IFDEF MSWINDOWS}'\/'{$ELSE}'/'{$ENDIF}, Trimmed)- 1));
      end
    else Result:= Trail(TPath.GetDirectoryName(FullPath))
  else
    if AcceptInvalidPaths
    then Result:= ''
    else RAISE Exception.Create('The path is invalid!' + CRLFw+ FullPath);    { GetDirectoryName shows an error message if the path is empty but the debuger won't stop. So I force the stop. }
end;


{ FILES WITH MULTI EXTENSIONS
  Works also when the file has multiple extensions (nume+extensie+extensie). It removes only the last ext. }
function ExtractOnlyName(CONST FileName: string): string;
VAR
   iPos: integer;
   s: string;
begin
 s:= ExtractFileName(FileName);
 iPos:= LastPos('.', s);       { It may happen that the user provides a file name without extension (I personally use this alot) }
 if iPos < 1
 then Result:= s
 else Result:= CopyTo(s, 1, iPos-1);
end;


{ Removed the last file extension.
  If the name is of type name +extension +extension, only the last extension will be removed.
  Works with UNC paths. }
function RemoveLastExtension(CONST FileName: string): string;
begin
 Result:= Tpath.GetFileNameWithoutExtension(FileName);
end;


{ Case insensitive version of ExtractFileExt }
function ExtractFileExtUp(CONST FileName: string): string;      // Old name: ExtractFileExtIns
begin
 Result:= UpperCase(ExtractFileExt(FileName));
end;


{ Appends a new file extension to the FileName but only if the last extension is not already the same as Ext.
  In other words, if it alreayd has the wanted extension, then don't add it again.
  Example:  AppendFileExtension('MyFile.pas',     '.bak') returns 'MyFile.pas.bak'
            AppendFileExtension('MyFile.pas.bak', '.bak') returns 'MyFile.pas.bak' }
function AppendFileExtension (CONST FileName, Ext: string): string;
begin
  var CurExt:= ExtractFileExt(FileName);
  if SameText(CurExt, Ext)
  then Result:= FileName
  else Result:= FileName+ Ext;
end;


{ Returns truncated path, relative to 'RelativeTo'.
  deprecated 'Use System.SysUtils.ExtractRelativePath instead'
  Example:  ExtractRelativePath('c:\windows\system32\user32.dll', 'c:\windows') returns system32\user32.dll.
  Works with UNC paths }
function ExtractRelativePath_(CONST FullPath, RelativeTo: string): string;
begin
 Result:= System.COPY(FullPath, Length(RelativeTo)+1, MaxInt);
end;


{ Example: C:\MyDocuments\1.doc  ->  C
  POSIX has no drive letters — returns ''. }
function ExtractDrive(CONST FullPath: string): string;
begin
 {$IFDEF MSWINDOWS}
 if Pos(':', FullPath) = 2
 then Result:= FullPath[1]
 else Result:= '';
 {$ELSE}
 Result:= '';
 {$ENDIF}
end;


{ Example: C:\MyDocuments\1.doc  ->  MyDocuments\1.doc
  A path with no drive letter (UNC, relative, or POSIX) is returned unchanged. }
function RemoveDrive(CONST FullPath: string): string;
begin
 {$IFDEF MSWINDOWS}
 VAR I:= Pos(':', FullPath);
 if I > 0
 then Result:= system.copy(FullPath, I + 2, Length(FullPath)) { +1 to jump over ':' and another +1 to jump over '\' }
 else Result:= FullPath;
 {$ELSE}
 Result:= FullPath;
 {$ENDIF}
end;


{ Receives the full path of a file. Replaces ONLY its name (keeps the folder and the extension).
  Ex: C:\test\Name.dll -> C:\test\NewName.dll
  Works with UNC paths }
function ReplaceOnlyName(CONST FileName, newName: string): string;
begin
 Result:= ExtractFilePath (FileName)+ newName+ ExtractFileExt  (FileName);
end;


{ Adauga un sir intre nume si extensie. Exemplu: daca adaug sirul ' backup' la fisierul 'c:\1\Shell32.DLL' ->  'c:\1\Shell32 backup.DLL'
  Works with UNC paths }
function AppendToFileName(CONST FileName, ApendedText: string): string;
begin
 Result:= ExtractFilePath (FileName)+
          ExtractOnlyName (FileName)+ ApendedText+
          ExtractFileExt  (FileName);
end;


{--------------------------------------------------------------------------------------------------
   INCREMENT FOLDER NAME
     Adds a number at the end of the path.
     If a folder with the same name already exists, it keeps incrementing the number until a unique (unalocated) folder name is found
     NOTE: when used with an UNC path, if the drive is not online, the result will be indentic with the input (no change, no increment)
     Old name: IncrementFolderName
--------------------------------------------------------------------------------------------------}
function MakeUniqueFolderName(CONST RootPath, FolderName: string): string;
VAR i: integer;
begin
  Result:= Trail(RootPath) + FolderName;
  i := 0;
  WHILE DirectoryExists(Result) DO
   begin      { check if dir exists and if so add a number and try again }
    inc(i);
    Result:= Trail(RootPath) + FolderName + ' ' + IntToStr(i);   { No trailing delimiter — keep the result format identical to the non-incremented branch }
   end;
end;


{ FileName itself when no such file exists. Else the first free name of 'name (2).ext', 'name (3).ext'...
  It creates nothing, so another program can take the name before the caller does. }
function MakeUniqueFileName(CONST FileName: string): string;
VAR i: Integer;
begin
  Result:= FileName;
  i:= 1;
  while FileExists(Result) do
   begin
    Inc(i);
    Result:= ChangeFileExt(FileName, '') + ' (' + IntToStr(i) + ')' + ExtractFileExt(FileName);
   end;
end;


{--------------------------------------------------------------------------------------------------
   INCREMENT FILE NAME
     Increments the trailing number in a filename.
     Example: 'File01.txt' -> 'File02.txt', 'Document9.pdf' -> 'Document10.pdf'
     If no number exists, behavior depends on IncrementStringNoEx (may append 0).
     Preserves leading zeros: 'File001.txt' -> 'File002.txt'.
     AddDash=TRUE inserts a dash before the number: 'File01.txt' -> 'File-02.txt'.
     Works with UNC paths.
--------------------------------------------------------------------------------------------------}
function IncrementFileName (CONST FileName: string; AddDash: Boolean = false): string;
VAR outFileName, outFileNumber: string;
begin
 SplitNumber_End(ExtractOnlyName(FileName), outFileName, outFileNumber);
 if AddDash
 then Result:= ExtractFilePath(FileName)+ outFileName+ '-'+ IncrementStringNoEx(outFileNumber)+ ExtractFileExt(FileName)
 else Result:= ExtractFilePath(FileName)+ outFileName+        IncrementStringNoEx(outFileNumber)+ ExtractFileExt(FileName);
end;


{ Same as IncrementFileName but it automatically adds a number if the file doesn't already ends with a number. Works with UNC paths }
function IncrementFileNameEx (CONST FileName: string; StartAt, NumberLength: Integer): string;
begin
 if FileEndsInNumber(FileName)
 then Result:= IncrementFileName(FileName)
 else Result:= AppendNumber2Filename(FileName, StartAt, NumberLength);
end;


// The extension must have a DOT.
function GetTimestampFileName(const Folder, Prefix, Extension: string): string;
begin
  ForceDirectoriesE(Folder);       { The caller is about to write this file, so a folder we cannot create must raise here. Does not raise when the folder already exists. }
  Result:= TPath.Combine(Folder, Prefix+ FormatDateTime('yyyy.mm.dd_hh.nn.ss_zzz', Now) + Extension);
end;







{-------------------------------------------------------------------------------------------------------------
   BACKUP
-------------------------------------------------------------------------------------------------------------}

{ Create a copy of the specified file in the same folder.
  It adds a number to the file name. If a file with the same name exists, it keeps incrementing until it finds the first empty slot.
  A digit that belongs to the name of the source is not counted up: song.mp3.bak, song.mp3_001.bak, song.mp3_002.bak.
  Returns '' in case of failure }
function BackupFileIncrement (CONST FileName: string; CONST DestFolder: string= ''; const NewExtension: string= '.bak'): string;
VAR
  First: string;
  i: Integer;
begin
 Assert(FileExists(FileName));

 if DestFolder= ''
 then Result:= FileName                                       // Keep file in same folder
 else Result:= Trail(DestFolder)+ ExtractFileName(FileName);  // Build new path

 if DestFolder<> '' then
   if NOT ForceDirectoriesB(DestFolder)
   then EXIT('');

 Result:= AppendFileExtension(Result, NewExtension);

 First:= Result;
 i:= 0;
 WHILE FileExists(Result) DO   { Find the first free number }
  begin
   Inc(i);
   Result:= AppendNumber2Filename(First, i, 3);
  end;

 TRY
   TFile.Copy(FileName, Result, TRUE);
 EXCEPT
   EXIT('');     { Documented contract: return '' on copy failure (matches BackupFileDate / BackupFileBak) }
 END;
end;


{ Create a copy of the specified file in the same folder.
  It adds the cur date to the file name.
  Old name:  FileMakeBackup }
function BackupFileDate(CONST FileName: string; TimeStamp: Boolean= TRUE; Overwrite : Boolean = TRUE): Boolean;
begin
 Result:= BackupFileDate(FileName, ExtractFilePath(FileName), TimeStamp, Overwrite)
end;


{ Creates a backup copy of FileName in DestFolder.
  If TimeStamp=True, appends current date/time to the backup filename.
  Returns True on success, False on failure (e.g., copy error). }
function BackupFileDate(CONST FileName, DestFolder: string; TimeStamp: Boolean= TRUE; Overwrite: Boolean = TRUE): Boolean;
VAR BackupName: string;
begin
 BackupName:= Trail(DestFolder)+ ExtractOnlyName(FileName);

 if TimeStamp
 then BackupName:= BackupName+ '  '+ DateTimeToStr_IO(Now)+ ExtractFileExt(FileName)
 else BackupName:= BackupName+ ' - backup'+ ExtractFileExt(FileName);

 TRY
   TFile.Copy(FileName, BackupName, Overwrite);
   Result:= TFile.Exists(BackupName);
 EXCEPT
   Result:= FALSE;
 END;
end;


{ Copies FileName into DestFolder, with the date and the time in the name, and returns the full name of the copy: 'Notes - 2026-01-31 235959.txt'.
  A second copy in the same second gets a number: 'Notes - 2026-01-31 235959 (2).txt'. An existing file is never overwritten.
  It creates DestFolder. It raises when the folder or the copy cannot be made.
  RecycleOldBackups finds the copies by this form of the name, so the form must not change. }
function BackupFileDated(CONST FileName, DestFolder: string): string;
begin
  ForceDirectoriesE(DestFolder);
  Result:= MakeUniqueFileName(IncludeTrailingPathDelimiter(DestFolder) + TPath.GetFileNameWithoutExtension(FileName) + ' - ' + FormatDateTime('yyyy"-"mm"-"dd hhnnss', Now) + ExtractFileExt(FileName));
  TFile.Copy(FileName, Result, FALSE);
end;


{$IFDEF MSWINDOWS}
{ The age of a copy that BackupFileDated made, as a text that sorts from old to new: '2026-01-31 235959 000001'.
  '' when Name is not a copy of the file BaseName + Ext. }
function backupAge(CONST Name, BaseName, Ext: string): string;
CONST
  STAMP = '0000-00-00 000000';                                  { 0 stands for any digit }
VAR
  Middle, Number: string;                                       { Middle: what stands between BaseName + ' - ' and Ext }
  i: Integer;
begin
  Result:= '';
  if NOT StartsText(BaseName + ' - ', Name) OR NOT EndsText(Ext, Name) then EXIT;
  Middle:= Copy(Name, Length(BaseName) + 4, Length(Name) - Length(BaseName) - 3 - Length(Ext));
  if Length(Middle) < Length(STAMP) then EXIT;
  for i:= 1 to Length(STAMP) do
    if STAMP[i] = '0'
    then
     begin
      if NOT CharInSet(Middle[i], ['0'..'9']) then EXIT;
     end
    else
      if Middle[i] <> STAMP[i] then EXIT;

  Number:= '1';                                                 { The first copy of a second has no number, the next one is '(2)': MakeUniqueFileName }
  if Length(Middle) > Length(STAMP) then
   begin
    if (Copy(Middle, Length(STAMP) + 1, 2) <> ' (') OR (Middle[Length(Middle)] <> ')') then EXIT;
    Number:= Copy(Middle, Length(STAMP) + 3, Length(Middle) - Length(STAMP) - 3);
    if (Number = '') OR (Length(Number) > 6) then EXIT;
    for i:= 1 to Length(Number) do
      if NOT CharInSet(Number[i], ['0'..'9']) then EXIT;
   end;
  Result:= Copy(Middle, 1, Length(STAMP)) + ' ' + StringOfChar('0', 6 - Length(Number)) + Number;
end;


{$WARN SYMBOL_PLATFORM OFF}   { W1002: faHidden, faSysFile and faArchive are marked 'platform'; this code is inside IFDEF MSWINDOWS }
{ Limits the copies that BackupFileDated makes of one file.
  FileName: the file that was copied. NewCopy: the copy just made, with its path; it always stays, and counts as one of the KeptCopies.
  All other copies of FileName in the folder of NewCopy count too, the hidden ones as well; the oldest ones go to the Recycle Bin. Other files are never touched.
  They go one by one, so a copy that another program holds open does not stop the others. It stays until the next call.
  On a drive without a Recycle Bin (NoRecycleBinReason) all copies stay, because RecycleItemSilent would delete them for good there.
  Raises EArgumentException, and touches nothing, when NewCopy is empty or KeptCopies is below 1. }
procedure RecycleOldBackups(CONST FileName, NewCopy: string; KeptCopies: Integer);
VAR
  Folder, BaseName, Ext, Age: string;
  Copies: TArray<string>;                                       { The age, then '|' and the file name }
  Rec: TSearchRec;
  i: Integer;
begin
  if NewCopy = ''
  then raise EArgumentException.Create('RecycleOldBackups: NewCopy is empty');
  if KeptCopies < 1
  then raise EArgumentException.Create('RecycleOldBackups: KeptCopies must be at least 1');

  Folder  := System.SysUtils.ExtractFilePath(ExpandFileName(NewCopy));
  Ext     := ExtractFileExt(FileName);
  BaseName:= TPath.GetFileNameWithoutExtension(FileName);
  Copies  := NIL;
  if FindFirst(Folder + BaseName + ' - *' + Ext, faArchive OR faHidden OR faSysFile, Rec) <> 0 then EXIT;      { No faDirectory: files only }
  TRY
    repeat
      if SameText(Rec.Name, ExtractFileName(NewCopy)) then Continue;
      Age:= backupAge(Rec.Name, BaseName, Ext);
      if Age <> ''
      then Copies:= Copies + [Age + '|' + Rec.Name];
    until FindNext(Rec) <> 0;
  FINALLY
    System.SysUtils.FindClose(Rec);
  END;

  if (Length(Copies) < KeptCopies) OR NOT DriveHasRecycleBin(Folder) then EXIT;
  TArray.Sort<string>(Copies);
  for i:= 0 to Length(Copies) - KeptCopies do
    RecycleItemSilent(Folder + Copy(Copies[i], Pos('|', Copies[i]) + 1, MaxInt));    { FALSE = it could not move: the next call tries again }
end;
{$WARN SYMBOL_PLATFORM ON}
{$ENDIF}


{ Creates a backup by appending .bak extension. Ex: File.txt -> File.txt.bak
  Returns True on success, False on failure. }
function BackupFileBak(CONST FileName: string): Boolean;
begin
 TRY
   TFile.Copy(FileName, FileName+'.bak', TRUE);
   Result:= TFile.Exists(FileName+'.bak');
 EXCEPT
   Result:= FALSE;
 END;
end;






{ Returns True if the filename (without extension) ends with a digit.
  Example: MyFile02.txt returns TRUE; MyFile.txt returns FALSE.
  Works with UNC paths. }
function FileEndsInNumber(CONST FileName: string): Boolean;
VAR ShortName: string;
begin
  ShortName:= ExtractOnlyName(FileName);

  if ShortName = ''
  then RAISE Exception.Create('FileEndsInNumber: Empty filename provided!');
  Result:= CharIsNumber(ShortName[Length(ShortName)]);
end;


{ Same as above but the user can specify how long the number should be.
  For example if StartAt is 1 and NumberLength is 3, then the result will be 001.
  Works with UNC paths }
function AppendNumber2Filename(CONST FileName: string; StartAt, NumberLength: Integer): string;
VAR sPath, sExt: string;
begin
 sPath:= ExtractFilePath(FileName);
 sExt := ExtractFileExt (FileName);
 Result:= sPath+ ExtractOnlyName(FileName)+ '_'+LeadingZeros(IntToStr(StartAt), NumberLength)+ sExt;
end;










{--------------------------------------------------------------------------------------------------
    VALIDATE FILE NAME
--------------------------------------------------------------------------------------------------}
{ Correct invalid characters in a filename. FileName = File name without path.
  UNC test does not apply to this function because the function only accepts filenames which are not UNC }
function CorrectFilename(CONST FileName: string; ReplaceWith: Char= ' '): string;
VAR i: Integer;
    InvalidChars: TCharArray;
begin
 InvalidChars := TPath.GetInvalidFileNameChars;
 Result:= FileName;

 for i:= 1 to Length(Result) DO
   if CharInArray(Result[I], InvalidChars)
   OR (Result[i] < ' ')
   then Result[i]:= ReplaceWith;

 Result:= Trim(Result);
end;











{--------------------------------------------------------------------------------------------------
   FILE TIME
--------------------------------------------------------------------------------------------------}

{ Extracts time from a filename where time is encoded at the end.
  The time must be in format 'HH-MM' at the end of the filename (before extension).
  Example: 'MyPicture 20-00.jpg' returns 20:00:00.
  Returns 0 if the time could not be extracted or is invalid. }
function ExtractTimeFromFileName(CONST FileName: string): TTime;
VAR
  s: string;
  LocalFormat: TFormatSettings;
begin
  Result:= 0;
  s:= ExtractOnlyName(FileName);

  { File name pattern is invalid (too short for 'HH-MM' format) }
  if Length(s) < 5
  then EXIT;

  { Extract last 5 characters (expected: 'HH-MM') }
  s:= System.Copy(s, Length(s) - 4, 5);
  ReplaceChar(s, '-', ':');

  { Use local TFormatSettings to avoid modifying global state (thread-safe) }
  LocalFormat:= TFormatSettings.Create;
  LocalFormat.TimeSeparator:= ':';
  Result:= StrToTimeDef(s, 0, LocalFormat);
end;


function DateToStr_IO(CONST DateTime: TDateTime): string;                                          { Original name: StrTimeToSeconds_unsafe }
begin
 Result:= FormatDateTime('YYYY-MM-DD', DateTime);
end;


function TimeToStr_IO(CONST DateTime: TDateTime): string;
begin
 Result:= FormatDateTime('hh.mm.ss', DateTime);
end;


{ Used to conver Date/Time to a string that is safe to use in a path. For example, instead of '2013/01/01' 15:32 it will return '2013-01-01 15,32' }
function DateTimeToStr_IO(CONST DateTime: TDateTime): string;
begin
 Result:= FormatDateTime('YYYY-MM-DD hh.mm.ss', DateTime);                                           // http://www.delphibasics.co.uk/RTL.asp?Name=FormatDateTime
end;


function DateTimeToStr_IO: string;
begin
 Result:= FormatDateTime('YYYY-MM-DD hh.mm.ss', Now);
end;





{--------------------------------------------------------------------------------------------------
   GET FILE SIZE
--------------------------------------------------------------------------------------------------}
{ Returns the size of all files in a folder }
function GetFolderSize(CONST Folder: string; CONST FileType: string= '*.*'; DigSubdirectories: Boolean= TRUE): Int64;
VAR
   i: Integer;
   Size: Int64;
   TSL: TStringList;
begin
 Result:= 0;
 TSL:= ListFilesOf(Folder, FileType, TRUE, DigSubdirectories);
 TRY
  for i:= 0 to TSL.Count-1 DO
   begin
    Size:= GetFileSize(TSL[i]);
    if Size > 0                 { GetFileSize returns -1 on error, for example when the file was deleted after the listing }
    then Result:= Result+ Size;
   end;
 FINALLY
  FreeAndNil(TSL);
 END;
end;


{ Same as GetFileSize but returns the size in b/kb/mb/etc }
function GetFileSizeFormat(CONST FileName: string): string;
begin
 if FileExists(FileName)
 then Result:= LightCore.FormatBytes(GetFileSize(FileName), 2)
 else Result:= '0 (file does not exist)';
end;


{ It works with >4GB files.
  On error, return -1 instead of raising an exception }
function GetFileSize(CONST FileName: String): Int64;
begin
  try
    Result:= TFile.GetSize(FileName);
  except
    Result:= -1;
  end;
end;




{--------------------------------------------------------------------------------------------------
   COMPARE
--------------------------------------------------------------------------------------------------}
{ Compare two files }
function CompareStreams(A, B: TStream; BufferSize: Integer = 4096): Boolean;  // Source: jcl
var
  BufferA, BufferB: array of Byte;
  ByteCountA, ByteCountB: Integer;
begin
  SetLength(BufferA, BufferSize);
  SetLength(BufferB, BufferSize);
  repeat
    ByteCountA := A.Read(BufferA[0], BufferSize);
    ByteCountB := B.Read(BufferB[0], BufferSize);

    Result := (ByteCountA = ByteCountB);
    Result := Result and CompareMem(BufferA, BufferB, ByteCountA);
  until (ByteCountA <> BufferSize) or (ByteCountB <> BufferSize) or not Result;
end;


{ Compare two files }
function CompareFiles(CONST FileA, FileB: TFileName; BufferSize: Integer = 4096): Boolean;
VAR A, B: TStream;
begin
  A:= TFileStream.Create(FileA, fmOpenRead or fmShareDenyWrite);
  TRY
    B:= TFileStream.Create(FileB, fmOpenRead or fmShareDenyWrite);
    TRY
      Result := CompareStreams(A, B, BufferSize);
    FINALLY
      FreeAndNil(B);
    end;
  FINALLY
    FreeAndNil(A);
  end;
end;


{Set the 'c' attibute on the specified file.
  As a result, the file will be compressed.
  Source: http://stackoverflow.com/questions/7002575/how-can-i-set-a-files-compression-attribute-in-delphi }







{--------------------------------------------------------------------------------------------------
   SPECIAL FOLDERS
--------------------------------------------------------------------------------------------------}






function GetMyDocuments: String;
begin
 Result:= Trail(TPath.GetDocumentsPath);
end;


function GetMyPictures: string;
begin
 Result:= Trail(TPath.GetPicturesPath);
end;


function GetMusicPath: string;
begin
 Result:= Trail(TPath.GetMusicPath);
end;


function GetMoviesPath: string;
begin
 Result:= Trail(TPath.GetMoviesPath);
end;


function GetDownloadsPath: string;
begin
 Result:= Trail(TPath.GetDownloadsPath);
end;


function GetTempFolder: String;
begin
 Result:= TPath.GetTempPath;    //  Trail(); ?
end;


{
  Returns either the home path of the user or the application's writable scratch directory or storage.

  You should use GetHomePath to store settings per user. For example: TFile.WriteAllText(TPath.GetHomePath() + TPath.DirectorySeparatorChar + 'sample.txt', s);

  On Windows        points to the user's application data folder.
  On Linux & OS X   points to the user's home folder, as defined by the $(HOME) environment variable.
  On iOS & Android  points to the device-specific location of the sandbox for the application; the iOS home location is individually defined for each application instance and for each iOS device.

  Windows XP       C:\Documents and Settings\<username>\Application Data  CSIDL_APPDATA
  Windows Vista+   C:\Users\<username>\AppData\Roaming                    FOLDERID_RoamingAppData
  OS X             /Users/<username>
  iOS Device       /private/var/mobile/Containers/Data/Application/<application ID>
  iOS Simulator    /Users/<username>/Library/Developer/CoreSimulator/Devices/<Device ID>/data/Containers/Data/Application/<application ID>
  Android          /data/data/<application ID>/files
  Linux            /home/<username>  Home Folder }
function GetHomePath: string;
begin
 Result:= TPath.GetHomePath;
end;

function GetDocumentsPath: string;
begin
 Result:= TPath.GetDocumentsPath;
end;

function GetSharedDocumentsPath: string;
begin
  Result:= TPath.GetSharedDocumentsPath;
end;


{
  Returns the path to a directory to store any data that your application needs store, regardless of the user, such as files, caches, resources, and preferences.

  Windows,      it points to the folder that contains the executable file.  C:\Program Files\<application folder>
  OSX & iOS,    it points to the library directory.
  Android,      it points to the device-specific location of the sandbox for the application; the iOS home location is individually defined for each application instance and for each iOS device. }
function GetLibraryPath: string;
begin
 Result:= TPath.GetLibraryPath;
end;


{
  Returns the path to the directory where your application can store cache files.

  On Windows and OS X - points to a user-specific, application-agnostic directory.
  On iOS and Android  - points to an application-specific, user-specific directory.

  Windows XP            C:\Documents and Settings\<username>\Local Settings\Application Data  CSIDL_LOCAL_APPDATA
  Windows Vista+        C:\Users\<username>\AppData\Local                                     FOLDERID_LocalAppData }
function GetCachePath: string;
begin
 Result:= TPath.GetCachePath;
end;


{
  PublicPath returns the path to the directory where you can store application data that can be shared with other applications.
  Note:
    In desktop applications, "shared" means "shared between different users".
    In mobile applications,  "shared" means "shared between different applications".

  Windows       it points to a system-wide directory.
  OS X          it points to a user-specific, application-agnostic directory.
  iOS Device    it returns an empty string as this directory is currently not supported.
  iOS Simulator it points to an application-specific, user-specific directory.
  Android       it points to an application-specific, user-specific directory.

  Windows XP       C:\Documents and Settings\All Users\Application Data       CSIDL_COMMON_APPDATA
  Windows Vista+   C:\ProgramData                                             FOLDERID_ProgramData
  OS X             /Users/<username>/Public
  iOS Device       -
  iOS Simulator    /Users/<username>/Library/Developer/CoreSimulator/Devices/<Device ID>/data/Containers/Data/Application/<application ID>/Public  NSSharedPublicDirectory
  Android          /storage/emulated/0/Android/data/<application ID>/files            }
function GetPublicPath: string;
begin
 Result:= TPath.GetPublicPath;
end;







function GetRandomFileName: string;
begin
 Result:= TPath.GetRandomFileName;
end;


function GetTempFileName: string;
begin
 Result:= TPath.GetTempFileName;
end;














{--------------------------------------------------------------------------------------------------
   PROCESS FOLDER STRING
--------------------------------------------------------------------------------------------------}

{ It accepts both incomplete and complete paths (only folder and folder + filename).
  NOTE! When a dir path is provided (without file name) it MUST end with a '\' separator else the function will treat the last folder as being the file name (without extension)!!!
  Example: 'c:\windows\system\me.txt' returns 'system'
  Works with UNC paths! }
function ExtractLastFolder(FullPath: string): string;
VAR i: Integer;
begin
 Result:= '';
 FullPath:= ExtractFilePath(FullPath);
 FullPath:= RemoveLastChar(FullPath);

 for i:= Length(FullPath) downto 1 DO                { Find first \ starting from the end of the string }
  if FullPath[i]= PathDelim
  then EXIT(system.COPY(FullPath, i+1, MaxInt));
end;


{ For c:\1\2\3\ returns c:\1\2
  http://stackoverflow.com/questions/22640879/how-to-get-path-to-the-parent-folder-of-a-certain-directory }
function ExtractParentFolder(CONST Folder: string): string;
begin
 Result:= TDirectory.GetParent(ExcludeTrailingPathDelimiter(Folder))
end;


{ For 'c:\1\2\3\' returns '1\'.
  For 'c:\1' it returns ''.
  For '\1\' returns the same.
  POSIX: for '/1/2/3/' returns '1/'.
  http://stackoverflow.com/questions/22640879/how-to-get-path-to-the-parent-folder-of-a-certain-directory }
function ExtractFirstFolder(CONST Folder: string): string;
VAR Start: Integer;
begin
 Start:= 1;
 {$IFDEF MSWINDOWS}
 var iPos:= Pos(':' + PathDelim, Folder);
 if iPos > 0
 then Start:= iPos + 2;
 {$ELSE}
 if (Folder <> '') AND (Folder[Low(Folder)] = PathDelim)
 then Start:= Low(Folder) + 1;     { strip leading '/' so the result is 'foo/' not '/foo' }
 {$ENDIF}

 Result:= System.COPY(Folder, Start, MaxInt);
 Result:= CopyTo(Result, 1, PathDelim, TRUE, FALSE, 2); { Copy until the 2nd separator; return '' if not found }
end;


{ Does the same as the function above but it accepts a file as input.
  Works with UNC paths.
  Crossplatform.

  Also exists:
     IOUtils.TDirectory.GetParent.
     It behaves differently. See http://stackoverflow.com/questions/35429699/system-ioutils-tdirectory-getparent-odd-behavior
     Also GetParent raises an exception if the given path is invalid or the directory DOES NOT exist
     So stick with TrimLastFolder.

  Example: for 'c:\windows\system' returns only 'c:\windows\'. It also works with incomplete paths like 'windows\system'
 }
function TrimLastFolder(const DirPath: string): string;
var
  TempPath: string;
  SeparatorPos: Integer;
begin
  TempPath := ExcludeTrailingPathDelimiter(DirPath); // Remove trailing delimiter if present
  SeparatorPos := LastDelimiter(TPath.DirectorySeparatorChar, TempPath); // Find the last directory separator
  if SeparatorPos > 0 then
    Result := IncludeTrailingPathDelimiter(Copy(TempPath, 1, SeparatorPos - 1)) // Get the path up to the last folder
  else
    Result := ''; // If no separator is found, return an empty string
end;







{-----------------------------------------------------------------------------------------------------------------------
   READ/WRITE TO A BINARY FILE
-----------------------------------------------------------------------------------------------------------------------}

{ Writes binary data in "Data" to disk file.
  Overwrite = FALSE and an existing file: Data is appended at its end.
  Empty Data is valid: the file is created (or emptied, with Overwrite = TRUE) and the result is TRUE.
  Returns TRUE if everything is OK. }
function BytesToFile(CONST FileName: string; CONST Data: TBytes; CONST Overwrite: Boolean= TRUE): Boolean;
VAR
  StreamFile: TFileStream;
  AccessType: Word;
  BytesWritten: Integer;
begin
  BytesWritten:= 0;
  if Overwrite
  then AccessType:= fmCreate
  else
    if FileExists(FileName)
    then AccessType:= fmOpenWrite
    else AccessType:= fmCreate;

  StreamFile:= TFileStream.Create(FileName, AccessType);
  TRY
    StreamFile.Position:= StreamFile.Size;  { Jump at the end of the file }
    if Length(Data) > 0                     { Data[0] of an empty array is a range error }
    then BytesWritten:= StreamFile.Write(Data[0], Length(Data));
    Result:= (BytesWritten = Length(Data));
  FINALLY
    FreeAndNil(StreamFile);
  END;
end;


{ The whole file. Raises when the file is missing or cannot be read.
  fmShareDenyNone: it also reads a file that another program holds open for writing. TFile.ReadAllBytes cannot do that. }
function BytesFromFile(CONST FileName: string): TBytes;
VAR Stream: TFileStream;
begin
  Stream:= TFileStream.Create(FileName, fmOpenRead OR fmShareDenyNone);
  TRY
    SetLength(Result, Stream.Size);
    Stream.ReadBuffer(Result, Length(Result));
  FINALLY
    FreeAndNil(Stream);
  END;
end;


{$IFDEF MSWINDOWS}
{ Writes Data to FileName and replaces an existing file.
  To the disk and not only into the memory of Windows: after a power cut the file is there. So it is slower than BytesToFile.
  Raises when the file cannot be created or not all bytes can be written, where BytesToFile answers FALSE for a full disk.
  Use it for the first step of a safe save: write a temporary file, then replace the old file by it (AtomicReplaceFile). }
procedure BytesToFileFlushed(CONST FileName: string; CONST Data: TBytes);
VAR Stream: TFileStream;
begin
  Stream:= TFileStream.Create(FileName, fmCreate);
  TRY
    Stream.WriteBuffer(Data, Length(Data));
    if NOT FlushFileBuffers(Stream.Handle)
    then RaiseLastOSError;
  FINALLY
    FreeAndNil(Stream);
  END;
end;
{$ENDIF}







{--------------------------------------------------------------------------------------------------
   FILE COPY/MOVE
--------------------------------------------------------------------------------------------------}
{ Copies a file and overwrites an existing DestName. Returns FALSE when the copy fails; the reason goes to the log. }
function CopyFile(const SourceName, DestName: string): Boolean;
begin
  TRY
    TFile.Copy(SourceName, DestName, True);
    Result:= TFile.Exists(DestName);
  EXCEPT
    on E: EInOutError do                                                                            { Includes EFileNotFoundException, EDirectoryNotFoundException, EPathTooLongException, and a failed CopyFile call }
      begin
        AppDataCore.LogError('CopyFile: cannot copy "'+ SourceName+ '" to "'+ DestName+ '". '+ E.Message);
        Result:= FALSE;
      end;
    on E: EArgumentException do                                                                     { Empty path, or invalid characters in it }
      begin
        AppDataCore.LogError('CopyFile: invalid path "'+ SourceName+ '" or "'+ DestName+ '". '+ E.Message);
        Result:= FALSE;
      end;
    on E: ENotSupportedException do                                                                 { A colon in the wrong place of the path }
      begin
        AppDataCore.LogError('CopyFile: invalid path "'+ SourceName+ '" or "'+ DestName+ '". '+ E.Message);
        Result:= FALSE;
      end;
  END;
end;


{ Copies a file to a destination folder (not full path).
  The filename is preserved from the source.
  Example: FileCopyQuick('c:\docs\file.txt', 'd:\backup\') copies to 'd:\backup\file.txt' }
function FileCopyQuick(CONST From_FullPath, To_DestFolder: string): boolean;
begin
  Result:= CopyFile(From_FullPath, Trail(To_DestFolder) + ExtractFileName(From_FullPath));
end;


{ Moves a file from one location to another.
  Returns True on success, False on failure.

  Overwrite = FALSE: TFile.Move refuses an existing To_FullPath (System.IOUtils.pas, TFile.CheckMoveParameters), so the target is not touched and the result is FALSE.
  Overwrite = TRUE:  an existing To_FullPath is replaced.
    Windows - MoveFileEx with MOVEFILE_REPLACE_EXISTING and MOVEFILE_COPY_ALLOWED. COPY_ALLOWED is what lets the move cross drives:
              "If the destination is on another drive, you must set the MOVEFILE_COPY_ALLOWED flag"
              https://learn.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-movefileexw
    Other   - FileMoveReplace. When the move fails, the existing target stays as it was. }
function FileMoveTo(CONST From_FullPath, To_FullPath: string; Overwrite: Boolean= FALSE): boolean;
begin
  {$IFDEF MSWINDOWS}
  if Overwrite
  then EXIT(Winapi.Windows.MoveFileEx(PChar(From_FullPath), PChar(To_FullPath), MOVEFILE_REPLACE_EXISTING OR MOVEFILE_COPY_ALLOWED));
  {$ELSE}
  if Overwrite
  then EXIT(FileMoveReplace(From_FullPath, To_FullPath));
  {$ENDIF}

  TRY
    TFile.Move(From_FullPath, To_FullPath);
    Result:= TFile.Exists(To_FullPath);
  EXCEPT
    on E: EInOutError do                                                                            { Includes EFileNotFoundException, EDirectoryNotFoundException, EPathTooLongException }
      begin
        AppDataCore.LogWarn('FileMoveTo: cannot move "'+ From_FullPath+ '" to "'+ To_FullPath+ '". '+ E.Message);
        Result:= FALSE;
      end;
    on E: EArgumentException do                                                                     { Empty path, or invalid characters in it }
      begin
        AppDataCore.LogWarn('FileMoveTo: invalid path "'+ From_FullPath+ '" or "'+ To_FullPath+ '". '+ E.Message);
        Result:= FALSE;
      end;
    on E: ENotSupportedException do                                                                 { A colon in the wrong place of the path }
      begin
        AppDataCore.LogWarn('FileMoveTo: invalid path "'+ From_FullPath+ '" or "'+ To_FullPath+ '". '+ E.Message);
        Result:= FALSE;
      end;
  END;
end;


{ Moves From_FullPath to To_FullPath and replaces an existing To_FullPath.
  When the move fails, an existing To_FullPath stays as it was, and the result is FALSE.
  Off Windows, FileMoveTo(Overwrite = TRUE) calls it.
    1. RenameFile, which is rename(2) off Windows (System.SysUtils.pas). On one file system rename(2) replaces To_FullPath in one atomic step,
       and when it fails "any file named by new shall be unaffected": https://pubs.opengroup.org/onlinepubs/9799919799/functions/rename.html
       On Windows RenameFile is MoveFile, which refuses an existing target, so there step 2 always runs.
    2. rename(2) fails across two file systems (EXDEV). Then the old To_FullPath is renamed aside, in its own folder (so on its own file system),
       TFile.Move copies the source and deletes it, and when that fails the old To_FullPath is renamed back. }
function FileMoveReplace(CONST From_FullPath, To_FullPath: string): Boolean;
VAR
  GUID: TGUID;
  OldTarget: string;
begin
  if System.SysUtils.RenameFile(From_FullPath, To_FullPath)
  then EXIT(TRUE);

  if NOT TFile.Exists(From_FullPath) then
    begin
      AppDataCore.LogWarn('FileMoveReplace: the source file does not exist: "'+ From_FullPath+ '"');
      EXIT(FALSE);
    end;

  { # Set the old target aside }
  OldTarget:= '';
  if TFile.Exists(To_FullPath) then
    begin
      CreateGUID(GUID);
      OldTarget:= To_FullPath+ '.'+ GUIDToString(GUID)+ '.old';
      if NOT System.SysUtils.RenameFile(To_FullPath, OldTarget) then
        begin
          AppDataCore.LogWarn('FileMoveReplace: cannot move "'+ From_FullPath+ '" to "'+ To_FullPath+ '": the existing target cannot be renamed.');
          EXIT(FALSE);
        end;
    end;

  { # Move }
  Result:= FALSE;
  TRY
    TFile.Move(From_FullPath, To_FullPath);
    Result:= TFile.Exists(To_FullPath);
  EXCEPT
    on E: EInOutError do                                                                            { Includes EFileNotFoundException, EDirectoryNotFoundException, EPathTooLongException }
      AppDataCore.LogWarn('FileMoveReplace: cannot move "'+ From_FullPath+ '" to "'+ To_FullPath+ '". '+ E.Message);
    on E: EArgumentException do                                                                     { Empty path, or invalid characters in it }
      AppDataCore.LogWarn('FileMoveReplace: invalid path "'+ From_FullPath+ '" or "'+ To_FullPath+ '". '+ E.Message);
    on E: ENotSupportedException do                                                                 { A colon in the wrong place of the path }
      AppDataCore.LogWarn('FileMoveReplace: invalid path "'+ From_FullPath+ '" or "'+ To_FullPath+ '". '+ E.Message);
  END;

  if OldTarget = '' then EXIT;

  { # Drop the old target, or put it back }
  if Result then
    begin
      if NOT TryDeleteFile(OldTarget)
      then AppDataCore.LogWarn('FileMoveReplace: the file was moved, but the old target cannot be deleted: "'+ OldTarget+ '"');
    end
  else
    begin
      if TFile.Exists(To_FullPath)                                                                  { A part copy, left by a copy across file systems that failed }
      then TryDeleteFile(To_FullPath);
      if NOT System.SysUtils.RenameFile(OldTarget, To_FullPath)
      then AppDataCore.LogError('FileMoveReplace: the move failed, and the old target cannot be put back. It is now "'+ OldTarget+ '"');
    end;
end;


{ Same as FileMoveTo but the user provides a folder for the second parameter instead of a full path.
  The filename is preserved from the source.
  If destination folder does not exist, it is created. The trailing slash of To_DestFolder is optional.
  Overwrite: the same as in FileMoveTo.
  Returns True on success, False on failure. }
function FileMoveToDir(CONST From_FullPath, To_DestFolder: string; Overwrite: Boolean= FALSE): boolean;
begin
  TRY
    ForceDirectoriesE(To_DestFolder);
    Result:= FileMoveTo(From_FullPath, Trail(To_DestFolder) + ExtractFileName(From_FullPath), Overwrite)
         AND (Overwrite OR NOT TFile.Exists(From_FullPath));                                        { Without Overwrite, a source that still exists is a failure }
  EXCEPT
    on E: EInOutError do                                                                            { Includes EFileNotFoundException, EDirectoryNotFoundException, EPathTooLongException }
      begin
        AppDataCore.LogWarn('FileMoveToDir: cannot move "'+ From_FullPath+ '" to folder "'+ To_DestFolder+ '". '+ E.Message);
        Result:= FALSE;
      end;
    on E: EArgumentException do                                                                     { Empty path, or invalid characters in it }
      begin
        AppDataCore.LogWarn('FileMoveToDir: invalid path "'+ From_FullPath+ '" or "'+ To_DestFolder+ '". '+ E.Message);
        Result:= FALSE;
      end;
    on E: ENotSupportedException do                                                                 { A colon in the wrong place of the path }
      begin
        AppDataCore.LogWarn('FileMoveToDir: invalid path "'+ From_FullPath+ '" or "'+ To_DestFolder+ '". '+ E.Message);
        Result:= FALSE;
      end;
  END;
end;


{ The one call that puts TempName in the place of FinalName. The rules stand above AtomicReplaceFile. }
function moveOver(CONST TempName, FinalName: string): Boolean;
begin
  {$IFDEF MSWINDOWS}
  Result:= Winapi.Windows.MoveFileEx(PChar(TempName), PChar(FinalName), MOVEFILE_REPLACE_EXISTING OR MOVEFILE_WRITE_THROUGH);
  {$ELSE}
  Result:= System.SysUtils.RenameFile(TempName, FinalName);     { POSIX rename(2): atomic replace-or-create }
  {$ENDIF}
end;


{ Atomically replace FinalName with TempName, where TempName is an already-fully-written
  file sitting in the SAME directory as FinalName. The point: a crash-safe save writes
  the new content to a temp sibling, then calls this — so a crash mid-write damages only
  the temp file and FinalName flips to the new content in one indivisible step.

  TempName and FinalName MUST be on the same volume (atomic rename is a same-filesystem
  operation). On success TempName no longer exists. Returns FALSE if the swap failed,
  in which case FinalName is left untouched (the caller should keep the old file rather
  than risk a non-atomic overwrite).

  Platform behaviour (verified against the D13 RTL and measured):
    Windows  - MoveFileEx with MOVEFILE_REPLACE_EXISTING. One call; atomically replaces
               an existing destination AND creates it when absent (first save), so no
               existence branch is needed. MOVEFILE_WRITE_THROUGH flushes the result to
               disk before returning, which also closes the power-loss window.
               NOT used: System.IOUtils.TFile.Replace — it wraps the ReplaceFile API but
               calls TPath.DoGetFullPath on the backup-file argument FIRST, so passing an
               empty backup name raises EInOutArgumentException "Path is empty" (measured).
               TFile.Replace also requires the destination to pre-exist (fails on a first
               save). Raw ReplaceFile(...,backup=nil,...) works but MoveFileEx is simpler
               and covers the first-save case in the same call.
    POSIX    - System.SysUtils.RenameFile delegates to libc rename(2), which atomically
               replaces an existing destination (or creates it) on the same filesystem.
               System.SysUtils.RenameFile handles the UTF-8 marshalling for us.
               Do NOT use TFile.Replace here:
               on POSIX it is a non-atomic copy+copy+delete. }
function AtomicReplaceFile(CONST TempName, FinalName: string): Boolean;
begin
  Result:= FALSE;
  if NOT TFile.Exists(TempName) then EXIT;     { nothing written — caller bug; refuse }
  TRY
    moveOver(TempName, FinalName);
    Result:= TFile.Exists(FinalName) AND NOT TFile.Exists(TempName);
  EXCEPT
    Result:= FALSE;     { FinalName left as it was — caller keeps the previous good file }
  END;
end;


{ AtomicReplaceFile for a caller that shows or logs why the swap failed. Read the rules above it: same folder, same volume.
  Raises EOSError when the swap failed: Message holds the text of the system, ErrorCode its number. FinalName is then left untouched, and TempName is still there.
  The number is read directly after the call, before another call to the system can replace it. }
procedure AtomicReplaceFileEx(CONST TempName, FinalName: string);
begin
  if NOT moveOver(TempName, FinalName)
  then RaiseLastOSError;
end;





{--------------------------------------------------------------------------------------------------
   FOLDER COPY/MOVE
--------------------------------------------------------------------------------------------------}

{$IFDEF MSWINDOWS}
{ TRUE when Folder is a reparse point (a junction, for example) whose target another program has open for writing.
  System.SysUtils.DirectoryExists opens such a folder and shares it only for reading, so it then answers FALSE and ListFilesOf skips the folder.
  The CreateFile call is the one of DirectoryExists. FALSE for a link whose target is gone and for a link that Windows does not let us read. }
function linkHeldOpen(CONST Folder: string): Boolean;
VAR
  Attr: DWORD;
  Handle: THandle;
begin
  Attr:= GetFileAttributes(PChar(Folder));
  if (Attr = INVALID_FILE_ATTRIBUTES) OR ((Attr AND FILE_ATTRIBUTE_REPARSE_POINT) = 0) then EXIT(FALSE);

  Handle:= CreateFile(PChar(Folder), GENERIC_READ, FILE_SHARE_READ, NIL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
  if Handle = INVALID_HANDLE_VALUE
  then EXIT(GetLastError = ERROR_SHARING_VIOLATION);
  CloseHandle(Handle);
  Result:= FALSE;
end;
{$ENDIF}


{ Copies folder content (files and subfolders) from FromFolder to ToFolder.
  Preserves the subfolder hierarchy: a file at FromFolder\sub\f.txt is copied to ToFolder\sub\f.txt.
  Empty subfolders are created too, but only when FileType names all files ('*.*' or '*').
  Returns the count of files that FAILED to copy (0 = all succeeded). An empty subfolder that cannot be created counts as one.
  When FileType names all files, a junction that another program holds open counts as one too: its files are not in the copy. }
function CopyFolder(CONST FromFolder, ToFolder : String; Overwrite: Boolean= True; CONST FileType: string= '*.*'): integer;
VAR
  s, Dst, SrcRoot, SrcRootX, RelPath, DestFile: string;
  TSL: TStringList;
  SubFolders: TStringDynArray;
begin
  Result:= 0;
  Dst:= Trail(ToFolder);
  SrcRoot:= Trail(FromFolder);

  TSL:= ListFilesOf(FromFolder, FileType, TRUE, DigSubdirectories);
  TRY
    { TSL holds no trace of a folder without files. Listed before anything is created, because ToFolder can lie inside FromFolder.
      The \\?\ form, for a subfolder over MAX_PATH: see ListFilesOf }
    SubFolders:= NIL;
    SrcRootX:= IncludeTrailingPathDelimiter(addExtendedPrefix(ExpandFileName(FromFolder)));
    if (FileType = '*.*') OR (FileType = '*')
    then SubFolders:= TDirectory.GetDirectories(SrcRootX, TSearchOption.soAllDirectories, NIL);

    { When the destination root cannot be created, every file we found fails.
      Returning that count keeps the documented contract (the result is a count of failed files) and is faster than letting the loop below raise once per file to reach the same number.
      Never 0, also for a source with no files: MoveFolder deletes the source when the result is 0. }
    if NOT ForceDirectoriesB(Dst)
    then EXIT(Max(TSL.Count, 1));

    for s in TSL do
      TRY
        { Compute path relative to FromFolder so we preserve the subfolder hierarchy.
          Case-insensitive prefix match on Windows because the filesystem may report a different case than the caller passed in. }
        {$IFDEF MSWINDOWS}
        if StartsText(SrcRoot, s)
        {$ELSE}
        if StartsStr(SrcRoot, s)
        {$ENDIF}
        then RelPath:= System.COPY(s, Length(SrcRoot) + 1, MaxInt)
        else RelPath:= ExtractFileName(s);                              { fallback — shouldn't happen in normal use }

        DestFile:= Dst + RelPath;
        { ExtendedLengthPath: a file that ListFilesOf found below a subfolder over MAX_PATH, and its copy, need the \\?\ form }
        ForceDirectoriesE(ExtendedLengthPath(ExtractFilePath(DestFile)));    { ensure the target subfolder exists. A raise here is caught below and counted as one failed file }
        TFile.Copy(ExtendedLengthPath(s), ExtendedLengthPath(DestFile), Overwrite);
      EXCEPT
        Inc(Result);  { Count failed copies }
      END;

    { The subfolders that no copied file has created: the empty ones }
    for s in SubFolders do
      begin
        {$IFDEF MSWINDOWS}
        if linkHeldOpen(s)
        then Inc(Result);     { ListFilesOf skipped it. With 0 here, MoveFolder would delete the source and report nothing }
        {$ENDIF}
        DestFile:= Dst + System.COPY(s, Length(SrcRootX) + 1, MaxInt);
        if System.SysUtils.DirectoryExists(s)                                { FALSE for a link whose target is gone }
        AND NOT System.SysUtils.DirectoryExists(ExtendedLengthPath(DestFile)) then
          TRY
            ForceDirectoriesE(ExtendedLengthPath(DestFile));
          EXCEPT
            Inc(Result);
          END;
      end;
   FINALLY
     FreeAndNil(TSL);
   end;
end;


{ TRUE when ToFolder is FromFolder itself or lies inside it. The body is below CheckFolderDeletable, after the guard routines it calls }
function moveTargetInsideSource(CONST FromFolder, ToFolder: string): Boolean; forward;

{ TRUE when a part of FromFolder would be copied into FromFolder itself. The body is below moveTargetInsideSource }
function moveCopiesIntoSource(CONST FromFolder, ToFolder: string): Boolean; forward;


{ Example: MoveFolder('c:\Documents', 'C:\Backups').
  It will overwrite all files in 'ToFolder' without asking.
  Raises, before anything is copied, when ToFolder is FromFolder itself or lies inside it: the delete of the source would take the copy with it.
  Raises also when a subfolder of FromFolder would land in FromFolder: D:\Photos\Photos moved to D:\Photos, when D:\Photos\Photos\Photos exists,
  or a ToFolder that holds a junction, a hard link or a symbolic link into FromFolder (see moveCopiesIntoSource),
  or a ToFolder where two different files of FromFolder would be written into one file (a link inside ToFolder, see moveOverwritesSourceFile).
  Raises after the copy, and keeps the source, when something could not be copied, a junction that another program holds open included.
  If you want feedback from user use LightVcl.Common.IO.MoveFolderMsg }
procedure MoveFolder(CONST FromFolder, ToFolder: String; SilentOverwrite: Boolean);
VAR FailedCount: Integer;
begin
  CheckFolderDeletable(FromFolder);   { Refuse before the copy: DeleteFolder below would refuse anyway, after copying everything }
  if moveTargetInsideSource(FromFolder, ToFolder)   { DeleteFolder below would delete the copy together with the source }
  then RAISE Exception.Create('MoveFolder: the destination '+ ToFolder+ ' is the source folder itself or lies inside it: '+ FromFolder+ CRLFw+ 'Nothing was copied, nothing was deleted.');
  if moveCopiesIntoSource(FromFolder, ToFolder)     { The same loss, for one file or subfolder }
  then RAISE Exception.Create('MoveFolder: the copy of a file or subfolder of '+ FromFolder+ ' in '+ ToFolder+ ' would lie inside the source folder.'+ CRLFw+ 'Nothing was copied, nothing was deleted.');
  FailedCount:= CopyFolder(FromFolder, ToFolder, SilentOverwrite);
  if FailedCount > 0
  then RAISE Exception.Create('MoveFolder: '+ IntToStr(FailedCount)+ ' file(s) could not be copied to '+ ToFolder+ CRLFw+ 'The source folder was NOT deleted: '+ FromFolder);  { Deleting the source here would destroy the files that were never copied! }
  DeleteFolder(FromFolder);
end;


{Moves the content of the FromFolder to the destination folder. The destination folder MUST be an incomplete path!
 Returns the location where the folder was moved.
 Example:  MoveFolder('c:\Documents\NewDocuments', 'OldDocuments') will move the NewDocuments folder to 'c:\Documents\OldDocuments'}
function MoveFolderRel(CONST FromFolder, ToRelFolder: string; Overwrite: Boolean): string;
begin
 {$IFDEF MSWINDOWS}
 if (Pos(':', ToRelFolder) > 0) OR TPath.IsPathRooted(ToRelFolder)
 {$ELSE}
 if TPath.IsPathRooted(ToRelFolder)                            { POSIX: ':' is a legal filename character; only '/' at start denotes absolute }
 {$ENDIF}
 then Raise Exception.Create('The input folder cannot be a full path!'+ CRLFw+ ToRelFolder);

 Result:= TrimLastFolder(FromFolder) + ToRelFolder;
 MoveFolder(FromFolder, Result, Overwrite);
end;


{ This is obsolete. Very slow. Intoarce un numar care arata cate fisiere nu au fost copiate (probleme) }
function MoveFolderSlow(CONST FromFolder, ToFolder: String; Overwrite: boolean): integer;
begin
 CheckFolderDeletable(FromFolder);   { Refuse before the copy: DeleteFolder below would refuse anyway, after copying everything }
 if moveTargetInsideSource(FromFolder, ToFolder)   { DeleteFolder below would delete the copy together with the source }
 then RAISE Exception.Create('MoveFolderSlow: the destination '+ ToFolder+ ' is the source folder itself or lies inside it: '+ FromFolder+ CRLFw+ 'Nothing was copied, nothing was deleted.');
 if moveCopiesIntoSource(FromFolder, ToFolder)     { The same loss, for one file or subfolder }
 then RAISE Exception.Create('MoveFolderSlow: the copy of a file or subfolder of '+ FromFolder+ ' in '+ ToFolder+ ' would lie inside the source folder.'+ CRLFw+ 'Nothing was copied, nothing was deleted.');
 Result:= CopyFolder(FromFolder, ToFolder, Overwrite);
 if Result = 0
 then DeleteFolder(FromFolder);   { Keep the source if anything failed to copy — deleting it would destroy the files that were never copied }
end;


{ Copies only the first CopyBytes bytes from SourceName to DestName. A source with fewer bytes is copied whole.
  If destination exists, it is overwritten.
  Useful for extracting headers or creating partial copies of large files.
  Uses a 10MB buffer for efficient copying. }
procedure CopyFileTop(const SourceName, DestName: string; CopyBytes: Int64);
const
  BufferSize = 10 * 1024 * 1024;  { 10 MB buffer }
var
  SrcStream, DestStream: TFileStream;
  Buffer: TBytes;
  NumToCopy, TotalCopied, Total: Int64;
begin
  Assert(CopyBytes > 0, 'CopyFileTop: CopyBytes must be positive');

  SetLength(Buffer, BufferSize);
  SrcStream:= TFileStream.Create(SourceName, fmOpenRead or fmShareDenyWrite);
  TRY
    DestStream:= TFileStream.Create(DestName, fmCreate);
    TRY
      TotalCopied:= 0;
      Total:= Min(CopyBytes, SrcStream.Size);
      while TotalCopied < Total do
      begin
        NumToCopy:= Min(BufferSize, Total - TotalCopied);
        SrcStream.ReadBuffer(Buffer[0], NumToCopy);
        DestStream.WriteBuffer(Buffer[0], NumToCopy);
        Inc(TotalCopied, NumToCopy);
      end;
    FINALLY
      FreeAndNil(DestStream);
    END;
  FINALLY
    FreeAndNil(SrcStream);
  END;
end;



{ Appends SegmentFile content to MasterFile.
  Separator (e.g., CRLF) is written before or after the segment based on SeparatorFirst.
  Both files must exist. Files are opened with exclusive access during operation. }
procedure AppendTo(CONST MasterFile, SegmentFile, Separator: string; SeparatorFirst: Boolean= TRUE);
VAR
   MasterStream, SegmentStream: TFileStream;
   UTF: UTF8String;

  procedure AddSeparator;
  begin
    if Separator > '' then
     begin
      UTF:= UTF8String(Separator);
      MasterStream.WriteBuffer(UTF[1], Length(UTF));   { Use Length(UTF) for byte count, not Length(Separator) }
     end;
  end;

begin
  { ExtendedLengthPath: MergeFiles gets the segment files from ListFilesOf, and their paths can pass MAX_PATH }
  Assert(FileExists(ExtendedLengthPath(MasterFile)) , 'MasterFile does not exist: ' + MasterFile);
  Assert(FileExists(ExtendedLengthPath(SegmentFile)), 'SegmentFile does not exist: '+ SegmentFile);
  Assert(NOT SameFileName(SegmentFile, MasterFile), 'SegmentFile = MasterFile!');

  MasterStream := TFileStream.Create(ExtendedLengthPath(MasterFile), fmOpenWrite or fmShareExclusive);
  TRY
    SegmentStream:= TFileStream.Create(ExtendedLengthPath(SegmentFile), fmOpenRead or fmShareDenyWrite);
    TRY
      MasterStream.Position:= MasterStream.Size;   { Move cursor at the end of the file }
      if SeparatorFirst                            { Add separator before Segment }
      then AddSeparator;

      MasterStream.CopyFrom(SegmentStream, 0);

      if NOT SeparatorFirst                        { Add separator after Segment }
      then AddSeparator;

    FINALLY
      FreeAndNil(SegmentStream);
    END;
  FINALLY
    FreeAndNil(MasterStream);
  END;
end;


{ Merge only 2 files and output a third file.
  This procedure does not change the two input files, while the 'AppendTo' procedure does. }
procedure MergeTwoFiles(CONST InpFile1, InpFile2, OutputFile, Separator: string; SeparatorFirst: Boolean= TRUE);
begin
 if SameFileName(ExpandFileName(OutputFile), ExpandFileName(InpFile2))   { the copy below would overwrite InpFile2 before it is read }
 then RAISE Exception.Create('MergeTwoFiles: the output file is the second input file: '+ InpFile2);
 TFile.Copy(InpFile1, OutputFile, TRUE);
 AppendTo(OutputFile, InpFile2, Separator, SeparatorFirst);
end;


{ Merge all files in the specified folder.
  FileType can be something like '*.*' or '*.exe;*.bin'
  When OutputFile exists, the files are added at its end. When it lies in Folder and matches FileType, it is not merged into itself and not counted. }
function MergeFiles(CONST Folder, FileType, OutputFile, Separator: string; DigSubdirectories: Boolean= FALSE; SeparatorFirst: Boolean= TRUE): Integer;       { Merge all files in the specified folder. FileType can be something like '*.*' or '*.exe;*.bin'. Returns the number of files merged }    { Separator is a text (ex CRLF) that will be added AFTER each Segment file }
VAR TSL: TStringList;
    CurFile: String;
    OutputStream: TFileStream;
    i: Integer;
begin
 TSL:= ListFilesOf(Folder, FileType, TRUE, DigSubdirectories);
 TRY
   for i:= TSL.Count-1 downto 0 do
     if SameFileName(ExpandFileName(TSL[i]), ExpandFileName(OutputFile))
     then TSL.Delete(i);
   Result:= TSL.Count;

   { The masterfile must exist otherwise 'AppendTo' will fail.
     So, if it doesn't exist, we create it. }
   if NOT FileExists(OutputFile) then
     begin
       OutputStream:= TFileStream.Create(OutputFile, fmCreate);
       FreeAndNil(OutputStream);
     end;

   for CurFile in TSL
    DO AppendTo(OutputFile, CurFile, Separator, SeparatorFirst);
 FINALLY
  FreeAndNil(TSL);
 END;
end;










{--------------------------------------------------------------------------------------------------
   DELETE FOLDER - THE GUARD
   A delete made by compiled code (a program, a DUnitX test) passes no hook of Claude Code,
   so DeleteFolder and EmptyDirectory test the path themselves.
   The same list as protectedReason in C:\Projects\Projects System\RecycleBin.exe\RecycleBin.dpr.
--------------------------------------------------------------------------------------------------}
{$IFDEF MSWINDOWS}
{ Path with every 8.3 short name expanded (C:\PROGRA~1 -> C:\Program Files), so a short name cannot slip past the tests.
  Returns Path unchanged when Windows cannot expand it, for example because the path does not exist. }
function guardLongPath(CONST Path: string): string;
VAR
  Len: DWORD;
  Ext: string;
begin
  Ext:= ExtendedLengthPath(Path);   { a path over MAX_PATH is read only in the \\?\ form; the result then has the prefix, which guardComparable strips }
  Len:= GetLongPathName(PChar(Ext), NIL, 0);   { the size needed, terminating null included }
  if Len = 0 then EXIT(Path);
  SetLength(Result, Len);
  Len:= GetLongPathName(PChar(Ext), PChar(Result), Len);   { the length copied, null not included }
  if (Len = 0) OR (Len >= DWORD(Length(Result))) then EXIT(Path);
  SetLength(Result, Len);
end;


{ The name of an existing folder as the disk stores it: every junction, symbolic link and 8.3 short name in it resolved, the last element included. '' when Windows cannot tell it.
  Folder must be a full path.
  A folder opens only with FILE_FLAG_BACKUP_SEMANTICS (https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-createfilew).
  Access 0 reads metadata only, so a folder that another program uses is no obstacle.
  https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-getfinalpathnamebyhandlew }
{$WARN SYMBOL_PLATFORM OFF}   { W1002: GetFinalPathNameByHandle and its flags are marked 'platform'; this code is inside IFDEF MSWINDOWS }
function guardFinalPathOfFolder(CONST Folder: string): string;
CONST
  Flags = FILE_NAME_NORMALIZED OR VOLUME_NAME_DOS;
VAR
  Handle: THandle;
  Len: DWORD;
begin
  Handle:= CreateFile(PChar(ExtendedLengthPath(Folder)), 0, FILE_SHARE_READ OR FILE_SHARE_WRITE OR FILE_SHARE_DELETE, NIL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
  if Handle = INVALID_HANDLE_VALUE then EXIT('');
  TRY
    Len:= GetFinalPathNameByHandle(Handle, NIL, 0, Flags);   { the size needed, terminating null included }
    if Len = 0 then EXIT('');
    SetLength(Result, Len);
    Len:= GetFinalPathNameByHandle(Handle, PChar(Result), Len, Flags);   { the length copied, null not included }
    if (Len = 0) OR (Len >= DWORD(Length(Result))) then EXIT('');
    SetLength(Result, Len);
  FINALLY
    CloseHandle(Handle);
  END;
end;
{$WARN SYMBOL_PLATFORM ON}


{ Path as the disk names it: every junction, symbolic link, subst letter, mapped network drive and 8.3 short name
  on the way to it resolved (C:\Documents and Settings\Name -> \\?\C:\Users\Name). Without it, such a second name
  of a protected folder passes every test, which compare names only.
  Read with guardFinalPathOfFolder from the deepest folder ABOVE the last element of Path that exists;
  the rest of Path is added back as written. The last element is never followed: DeleteFolder removes a folder
  that is itself a link as a link only.
  Returns '' when no such folder exists or Windows cannot open it. }
function guardFinalPath(CONST Path: string): string;
VAR Folder, Parent, Tail: string;
begin
  Folder:= ExtractFileDir(Path);
  Tail  := PathDelim + ExtractFileName(Path);
  { FollowLink FALSE: with TRUE the RTL opens a link with GENERIC_READ (System.SysUtils.pas, DirectoryExists), which the
    deny entry of C:\Documents and Settings refuses, so that junction would count as missing and never be resolved }
  { ExtendedLengthPath: a junction that lies past MAX_PATH is found and resolved too. With the plain form the walk
    climbed above it, and the rest of the path was added back unresolved (T155) }
  while NOT System.SysUtils.DirectoryExists(ExtendedLengthPath(Folder), FALSE) do
   begin
    Parent:= ExtractFileDir(Folder);
    if (Parent = '') OR (Parent = Folder) then EXIT('');
    Tail  := PathDelim + ExtractFileName(Folder) + Tail;
    Folder:= Parent;
   end;

  Result:= guardFinalPathOfFolder(Folder);
  if Result <> ''
  then Result:= ExcludeTrailingPathDelimiter(Result) + Tail;
end;


{ Path in the one shape the tests compare: no \\?\ or \\.\ prefix, an administrative share (\\host\c$\Windows)
  written as its drive (c:\Windows), no trailing backslash. With ExpandShortNames, also the long names (reads the disk). }
function guardComparable(CONST Path: string; ExpandShortNames: Boolean): string;
VAR
  Rest: string;
  SlashPos: Integer;
begin
  if ExpandShortNames
  then Result:= guardLongPath(Path)
  else Result:= Path;

  { # Strip the long-path prefix }
  if SameText(System.Copy(Result, 1, 8), '\\?\UNC\')
  then Result:= '\\' + System.Copy(Result, 9, MaxInt)
  else
    if (System.Copy(Result, 1, 4) = '\\?\') OR (System.Copy(Result, 1, 4) = '\\.\')
    then Result:= System.Copy(Result, 5, MaxInt);

  { # \\host\X$ is drive X: of that host }
  if System.Copy(Result, 1, 2) = '\\' then
   begin
    Rest:= System.Copy(Result, 3, MaxInt);
    SlashPos:= Pos(PathDelim, Rest);
    if SlashPos > 0 then
     begin
      Rest:= System.Copy(Rest, SlashPos + 1, MaxInt);   { X$ or X$\folder }
      if (Length(Rest) >= 2) AND CharInSet(Rest[1], ['a'..'z', 'A'..'Z']) AND (Rest[2] = '$')
      AND ((Length(Rest) = 2) OR (Rest[3] = PathDelim))
      then Result:= Rest[1] + ':\' + System.Copy(Rest, 4, MaxInt);
     end;
   end;

  Result:= ExcludeTrailingPathDelimiter(Result);
end;


{ True when Path is Folder itself or lies inside it. Both come from guardComparable. }
function guardSameOrInside(CONST Path, Folder: string): Boolean;
begin
  Result:= SameText(Path, Folder)
        OR SameText(System.Copy(Path, 1, Length(Folder) + 1), Folder + PathDelim);
end;


{ The Windows folder, the program folders and ProgramData, read from the environment (a Windows on another drive is covered),
  plus the standard C: locations for a process started with an empty environment.
  A 32-bit process reads "Program Files (x86)" from %ProgramFiles%, a 64-bit one "Program Files"; %ProgramW6432% and %ProgramFiles(x86)% fill the other one. }
function guardSystemFolders: TArray<string>;
VAR List: TArray<string>;

  procedure add(CONST Folder: string);
  begin
    if Folder <> ''
    then List:= List + [guardComparable(ExpandFileName(Folder), TRUE)];
  end;

begin
  add(GetEnvironmentVariable('SystemRoot'));
  add(GetEnvironmentVariable('windir'));
  add(GetEnvironmentVariable('ProgramFiles'));
  add(GetEnvironmentVariable('ProgramFiles(x86)'));
  add(GetEnvironmentVariable('ProgramW6432'));
  add(GetEnvironmentVariable('ProgramData'));
  add('C:\Windows');
  add('C:\Program Files');
  add('C:\Program Files (x86)');
  add('C:\ProgramData');
  Result:= List;
end;


{ The folder that holds the user profiles (C:\Users), read from the profile paths in the environment, plus the standard C:\Users. }
function guardUsersFolders: TArray<string>;
VAR List: TArray<string>;

  procedure addParentOf(CONST Profile: string);
  begin
    if Profile <> ''
    then List:= List + [ExtractFileDir(guardComparable(ExpandFileName(Profile), TRUE))];
  end;

begin
  addParentOf(GetEnvironmentVariable('USERPROFILE'));
  addParentOf(GetEnvironmentVariable('PUBLIC'));
  List:= List + [guardComparable('C:\Users', TRUE)];
  Result:= List;
end;


{ Why Bare must never be deleted, or ''. Bare comes from guardComparable. }
function guardRefusalOf(CONST Bare: string): string;
VAR Drive, Parent, Folder: string;
begin
  Drive:= ExtractFileDrive(Bare);

  { # Drive root, share root, and a folder directly under one }
  if Drive = '' then EXIT('the path names no drive and no share');

  { # A stream name. NTFS opens a folder under the name of its index stream too: C:\Users\Name::$INDEX_ALLOCATION is the profile itself.
      ExtractFileDir splits such a name at the colon, so the rules below would never see the real parent folder.
      A colon is a reserved character in a file name, so after the drive part it can only start a stream name:
      https://learn.microsoft.com/en-us/windows/win32/fileio/naming-a-file }
  if Pos(DriveDelim, Bare, 3) > 0 then EXIT('a stream name: a colon after the drive');
  if SameText(Bare, Drive) then
    if System.Copy(Drive, 1, 2) = '\\'
    then EXIT('a share root')
    else EXIT('a drive root');
  Parent:= ExcludeTrailingPathDelimiter(ExtractFileDir(Bare));
  if SameText(Parent, Drive) then EXIT('a folder directly under a drive root or a share root');

  { # The share named Users. Windows can share C:\Users under that name, and no pass of FolderDeleteRefusal maps
      \\host\Users\Name back to C:\Users, so the Users rules below never match it. The profile (\\host\Users\Name) is refused
      by the rule above, as a folder directly under a share root. This rule refuses a folder directly inside the profile }
  if (System.Copy(Drive, 1, 2) = '\\') AND SameText(ExtractFileName(Drive), 'Users')
  AND SameText(ExcludeTrailingPathDelimiter(ExtractFileDir(Parent)), Drive)
  then EXIT('a folder directly inside a user profile, reached over the share named Users');

  { # System folders and every folder that holds one. A folder INSIDE one (C:\Windows\Temp\x) is not refused }
  for Folder in guardSystemFolders do
    if guardSameOrInside(Folder, Bare) then EXIT('a system folder, or a folder that holds one');

  { # The Users folder, every folder that holds it, every profile folder in it, and every folder directly inside a profile }
  for Folder in guardUsersFolders do
   begin
    if guardSameOrInside(Folder, Bare) then EXIT('the Users folder, or a folder that holds it');
    if SameText(Parent, Folder) then EXIT('a user profile folder');
    if SameText(ExcludeTrailingPathDelimiter(ExtractFileDir(Parent)), Folder) then EXIT('a folder directly inside a user profile');
   end;

  Result:= '';
end;


{ TRUE when the reparse tag has the Name Surrogate bit (bit 29): the entry stands for another named entity, as a
  junction (IO_REPARSE_TAG_MOUNT_POINT $A0000003) or a symbolic link (IO_REPARSE_TAG_SYMLINK $A000000C) does.
  FALSE for a OneDrive placeholder (IO_REPARSE_TAG_CLOUD $9000001A), whose files are its own.
  The IsReparseTagNameSurrogate macro of winnt.h, which the Delphi RTL does not declare:
  https://learn.microsoft.com/en-us/windows/win32/api/winnt/nf-winnt-isreparsetagnamesurrogate
  The bit layout of a tag (M = bit 31, R = 30, N = 29, D = 28), MS-FSCC 2.1.2.1:
  https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-fscc/c8e77b37-3909-4fe6-a4ea-2b9d423b1ee4 }
function IsReparseTagNameSurrogate(Tag: Cardinal): Boolean;
begin
  Result:= (Tag AND $20000000) <> 0;
end;


{ True when Folder itself is a name-surrogate reparse point: a junction, a directory symbolic link, a mounted folder.
  Another reparse point (a OneDrive placeholder) is a normal folder here. When the tag cannot be read, the folder counts as a link.
  GetFileAttributes returns the attributes of the link, not of its target:
  https://learn.microsoft.com/en-us/windows/win32/fileio/symbolic-link-effects-on-file-systems-functions
  FindFirstFile on a folder path with no wildcard and no trailing backslash reports that folder itself, and dwReserved0 holds
  its reparse tag when dwFileAttributes has FILE_ATTRIBUTE_REPARSE_POINT:
  https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-findfirstfilew
  https://learn.microsoft.com/en-us/windows/win32/api/minwinbase/ns-minwinbase-win32_find_dataw }
function isLinkFolder(CONST Folder: string): Boolean;
VAR
  Attr: DWORD;
  FindData: TWin32FindData;
  Handle: THandle;
begin
  Attr:= GetFileAttributes(PChar(Folder));
  if (Attr = INVALID_FILE_ATTRIBUTES) OR ((Attr AND FILE_ATTRIBUTE_REPARSE_POINT) = 0) then EXIT(FALSE);

  Handle:= FindFirstFile(PChar(ExcludeTrailingPathDelimiter(Folder)), FindData);
  if Handle = INVALID_HANDLE_VALUE then EXIT(TRUE);
  Winapi.Windows.FindClose(Handle);
  Result:= ((FindData.dwFileAttributes AND FILE_ATTRIBUTE_REPARSE_POINT) = 0)   { the two reads disagree: count it as a link }
        OR IsReparseTagNameSurrogate(FindData.dwReserved0);
end;


{ Deletes everything inside Folder, then Folder itself. Best effort, like TDirectory.Delete: a failure on one entry does not stop the others.
  An entry that is a name-surrogate reparse point (a junction, a symbolic link, a mounted folder) is removed as a link and NEVER entered,
  so the files of its target survive. TDirectory.Delete enters every entry that has faDirectory, links included
  (WalkThroughDirectory in c:\Delphi\Delphi 13\source\rtl\common\System.IOUtils.pas).
  Any other reparse point (a OneDrive placeholder, IO_REPARSE_TAG_CLOUD) holds its own files, so it is entered and emptied like a normal folder.
  The attribute: https://learn.microsoft.com/en-us/windows/win32/fileio/file-attribute-constants
  The tag is in FindData.dwReserved0 when the attribute is set: https://learn.microsoft.com/en-us/windows/win32/fileio/reparse-point-tags
  RemoveDirectory removes a junction "regardless of whether the target directory is empty or not":
  https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-removedirectoryw
  DeleteFile on a symbolic link deletes the link, not the target:
  https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-deletefilew
  A path that passes MAX_PATH is handed to Windows in the \\?\ form (ExtendedLengthPath), so it is deleted too.
  The plain form left those files, and every folder that held them, in place (T155). Folder must be absolute. }
{$WARN SYMBOL_PLATFORM OFF}   { W1002: TSearchRec.FindData is marked 'platform'; this code is inside IFDEF MSWINDOWS }
procedure deleteTreeNoLinks(CONST aFolder: string);
VAR
  SearchRec: TSearchRec;
  Folder, Entry: string;
  IsDir, IsLink: Boolean;
begin
  Folder:= ExtendedLengthPath(aFolder);   { a short path stays plain, as before; once prefixed, every entry below keeps the prefix }
  if FindFirst(IncludeTrailingPathDelimiter(Folder) + '*', faAnyFile, SearchRec) = 0 then
  TRY
    REPEAT
      if (SearchRec.Name = '.') OR (SearchRec.Name = '..') then Continue;
      Entry := ExtendedLengthPath(IncludeTrailingPathDelimiter(Folder) + SearchRec.Name);   { a short folder can hold a name that takes the path past MAX_PATH }
      IsDir :=(Cardinal(SearchRec.Attr) AND FILE_ATTRIBUTE_DIRECTORY) <> 0;       { On Windows, Attr is FindData.dwFileAttributes (FindMatchingFile, System.SysUtils.pas) }
      IsLink:= ((Cardinal(SearchRec.Attr) AND FILE_ATTRIBUTE_REPARSE_POINT) <> 0)
           AND IsReparseTagNameSurrogate(SearchRec.FindData.dwReserved0);

      if IsLink then
        if IsDir
        then RemoveDirectory(PChar(Entry))      { a junction or a directory symbolic link: the link goes, the target stays }
        else Winapi.Windows.DeleteFile(PChar(Entry))
      else
        if IsDir
        then deleteTreeNoLinks(Entry)
        else
         begin
          SetFileAttributes(PChar(Entry), FILE_ATTRIBUTE_NORMAL);   { clear read-only, hidden, system, as TDirectory.Delete does }
          Winapi.Windows.DeleteFile(PChar(Entry));
         end;
    UNTIL FindNext(SearchRec) <> 0;
  FINALLY
    System.SysUtils.FindClose(SearchRec);
  END;

  SetFileAttributes(PChar(Folder), FILE_ATTRIBUTE_NORMAL);
  RemoveDirectory(PChar(Folder));
end;
{$WARN SYMBOL_PLATFORM ON}

{$ELSE}

{ Off Windows: the root folder, a folder directly under it, and the home folder with every folder that holds it.
  A folder INSIDE the home folder is not refused: on Android the home folder is the app's own storage. }
function guardRefusalOfPosix(CONST Full: string): string;
VAR Bare, Parent, Home: string;
begin
  Bare:= ExcludeTrailingPathDelimiter(Full);
  if (Bare = '') OR (Bare = PathDelim) then EXIT('the root folder');
  Parent:= ExtractFileDir(Bare);
  if (Parent = '') OR (Parent = PathDelim) then EXIT('a folder directly under the root folder');
  Home:= ExcludeTrailingPathDelimiter(TPath.GetHomePath);
  if (Home <> '') AND ((Home = Bare) OR StartsStr(Bare + PathDelim, Home))
  then EXIT('the home folder, or a folder that holds it');
  Result:= '';
end;
{$ENDIF}


{ Why DeleteFolder and EmptyDirectory refuse Path, or '' when they accept it. Deletes nothing, writes nothing.
  Refused on Windows: an empty path, a drive root, a share root, a folder directly under one (C:\Projects),
  the Windows folder, Program Files, Program Files (x86), ProgramData, the Users folder, a user profile,
  a folder directly inside a profile (C:\Users\Name\Documents), and every folder that holds one of these.
  Also refused: a path with a colon after the drive part, which is a stream name (C:\Users\Name::$INDEX_ALLOCATION is the profile itself).
  Also refused: a folder directly inside a profile that is reached over a share named Users (\\host\Users\Name\Documents).
  Path is tested as written, again with its 8.3 short names expanded, and again as the disk names it
  (guardFinalPath: a junction, a subst letter or a mapped drive on the way resolved). A path that does not exist is tested too. }
function FolderDeleteRefusal(CONST Path: string): string;
VAR Full {$IFDEF MSWINDOWS}, DiskPath {$ENDIF}: string;
begin
  if Trim(Path) = '' then EXIT('the path is empty');
  Full:= ExpandFileName(Path);
  {$IFDEF MSWINDOWS}
  Result:= guardRefusalOf(guardComparable(Full, FALSE));
  if Result = ''
  then Result:= guardRefusalOf(guardComparable(Full, TRUE));
  if Result = '' then
   begin
    DiskPath:= guardFinalPath(ExcludeTrailingPathDelimiter(Full));
    if DiskPath <> ''
    then Result:= guardRefusalOf(guardComparable(DiskPath, FALSE));
   end;
  {$ELSE}
  Result:= guardRefusalOfPosix(Full);
  {$ENDIF}
end;


procedure CheckFolderDeletable(CONST Path: string);
VAR Reason: string;
begin
  Reason:= FolderDeleteRefusal(Path);
  if Reason <> ''
  then RAISE EProtectedFolder.Create('Refused to delete "'+ Path+ '": '+ Reason+ '. Nothing was deleted.');
end;


{ TRUE when ToFolder is FromFolder itself or lies inside it. MoveFolder deletes FromFolder after the copy, and the copy with it.
  Compared by name and, on Windows, as the disk names both folders: D:\Link\Backup lies inside C:\Data when D:\Link is a junction to C:\Data.
  ToFolder is followed to its end, so a destination that is itself a junction into the source is found.
  FromFolder is followed only above its last element: DeleteFolder removes a source that is itself a link as a link only.
  When Windows cannot name one of the two folders, only the names decide. }
function moveTargetInsideSource(CONST FromFolder, ToFolder: string): Boolean;
VAR Source, Target {$IFDEF MSWINDOWS}, DiskSource, DiskTarget {$ENDIF}: string;
begin
  Source:= ExcludeTrailingPathDelimiter(ExpandFileName(FromFolder));
  Target:= ExcludeTrailingPathDelimiter(ExpandFileName(ToFolder));
  {$IFDEF MSWINDOWS}
  { # By name }
  if guardSameOrInside(guardComparable(Target, TRUE), guardComparable(Source, TRUE)) then EXIT(TRUE);

  { # As the disk names them. guardFinalPath never follows the last element, so Target gets one more element: '*', which no folder has as its name }
  DiskSource:= guardFinalPath(Source);
  DiskTarget:= guardFinalPath(Target + PathDelim + '*');
  Result:= (DiskSource <> '') AND (DiskTarget <> '')
       AND guardSameOrInside(guardComparable(DiskTarget, FALSE), guardComparable(DiskSource, TRUE));
  {$ELSE}
  Result:= (Target = Source) OR StartsStr(Source + PathDelim, Target);
  {$ENDIF}
end;


{$IFDEF MSWINDOWS}
{ TRUE when the copy of a file would overwrite a file of the source: the destination already holds, under the name of a source file,
  a hard link or a symbolic link to a file of the source. CopyFile writes through both, so that source file loses its content
  before it is copied, and MoveFolder then deletes the source.
  TRUE also for a symbolic link in the destination that cannot be opened: CopyFile would create its target, which can lie in the source.
  Raises, with its own message, when two names in the destination are one file or one folder (a hard link, a symbolic link, a junction):
  one source file would overwrite the other. Two source files with the same content are no loss.
  A file or folder is recognised by its volume serial number and file index, which are the same for all its names:
  https://learn.microsoft.com/en-us/windows/win32/api/fileapi/ns-fileapi-by_handle_file_information
  Nothing is refused before a link was found, because the index is not guaranteed to be unique on every file system (ReFS).
  SourceX: the source in the \\?\ form, with a trailing backslash. SubFolders: all its subfolders, in the same form. }
{$WARN SYMBOL_PLATFORM OFF}   { W1002: TSearchRec.FindData is marked 'platform'; this code is inside IFDEF MSWINDOWS }
function moveOverwritesSourceFile(CONST SourceX, Target: string; CONST SubFolders: TStringDynArray): Boolean;
VAR
  Sources: TDictionary<string, string>;   { readKey of a file or folder in the destination -> the source file or folder that would be copied there }
  HasLink: Boolean;

  { Key: the same text for every name of one file or folder. Access 0 reads metadata only, so a file that another program has open is no obstacle. A link is followed }
  function readKey(CONST FileName: string; OUT Key: string; OUT LinkCount: DWORD): Boolean;
  VAR
    Handle: THandle;
    Info: TByHandleFileInformation;
  begin
    Handle:= CreateFile(PChar(FileName), 0, FILE_SHARE_READ OR FILE_SHARE_WRITE OR FILE_SHARE_DELETE, NIL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, 0);
    if Handle = INVALID_HANDLE_VALUE then EXIT(FALSE);
    Result:= GetFileInformationByHandle(Handle, Info);
    CloseHandle(Handle);
    if NOT Result then EXIT;
    Key:= IntToHex(Info.dwVolumeSerialNumber, 8) + IntToHex(Info.nFileIndexHigh, 8) + IntToHex(Info.nFileIndexLow, 8);
    LinkCount:= Info.nNumberOfLinks;
  end;

  { FALSE for two folders, and for a source file that cannot be read: the move is then refused and nothing is lost }
  function sameContent(CONST FileA, FileB: string): Boolean;
  begin
    TRY
      Result:= CompareFiles(FileA, FileB);
    EXCEPT
      on EStreamError do Result:= FALSE;
    END;
  end;

  { FALSE when Dest cannot be opened }
  function addName(CONST Source, Dest: string; IsLink: Boolean): Boolean;
  VAR
    Key, First: string;
    LinkCount: DWORD;
  begin
    Result:= readKey(Dest, Key, LinkCount);
    if NOT Result then EXIT;
    if IsLink OR (LinkCount > 1)
    then HasLink:= TRUE;

    if NOT Sources.TryGetValue(Key, First)
    then Sources.Add(Key, Source)
    else
      if HasLink AND NOT sameContent(First, Source)
      then RAISE Exception.Create('The folder was not moved: in the destination '+ Target+ ' the names of these two are one file or one folder (a hard link, a symbolic link or a junction), so one would overwrite the other:'
                  + CRLFw+ First+ CRLFw+ Source+ CRLFw+ 'Nothing was copied, nothing was deleted.');
  end;

  { Adds DestFolder, and its files that have the name of a file in SourceFolder. FALSE when a symbolic link to a file cannot be opened }
  function addFolder(CONST SourceFolder, DestFolder: string): Boolean;
  VAR
    SearchRec: TSearchRec;
    IsSymLink: Boolean;
  begin
    Result:= TRUE;
    if NOT System.SysUtils.DirectoryExists(DestFolder, FALSE) then EXIT;
    addName(SourceFolder, DestFolder, isLinkFolder(ExcludeTrailingPathDelimiter(DestFolder)));
    if FindFirst(DestFolder + '*', faAnyFile, SearchRec) <> 0 then EXIT;
    TRY
      REPEAT
        if (SearchRec.Attr AND faDirectory) <> 0 then Continue;
        if GetFileAttributes(PChar(SourceFolder + SearchRec.Name)) = INVALID_FILE_ATTRIBUTES then Continue;   { nothing is copied over it }
        IsSymLink:= ((Cardinal(SearchRec.Attr) AND FILE_ATTRIBUTE_REPARSE_POINT) <> 0)
                AND IsReparseTagNameSurrogate(SearchRec.FindData.dwReserved0);
        if NOT addName(SourceFolder + SearchRec.Name, DestFolder + SearchRec.Name, IsSymLink)
        AND IsSymLink
        then EXIT(FALSE);
      UNTIL FindNext(SearchRec) <> 0;
    FINALLY
      System.SysUtils.FindClose(SearchRec);
    END;
  end;

  function holdsLinkedFile(CONST SourceFolder: string): Boolean;
  VAR
    SearchRec: TSearchRec;
    Key: string;
    LinkCount: DWORD;
  begin
    Result:= FALSE;
    if FindFirst(SourceFolder + '*', faAnyFile, SearchRec) <> 0 then EXIT;
    TRY
      REPEAT
        if ((SearchRec.Attr AND faDirectory) = 0)
        AND readKey(SourceFolder + SearchRec.Name, Key, LinkCount)
        AND Sources.ContainsKey(Key)
        then EXIT(TRUE);
      UNTIL FindNext(SearchRec) <> 0;
    FINALLY
      System.SysUtils.FindClose(SearchRec);
    END;
  end;

VAR TargetX, SubFolder: string;
begin
  HasLink:= FALSE;
  TargetX:= IncludeTrailingPathDelimiter(addExtendedPrefix(Target));
  Sources:= TDictionary<string, string>.Create;
  TRY
    if NOT addFolder(SourceX, TargetX) then EXIT(TRUE);
    for SubFolder in SubFolders do
      if NOT addFolder(SubFolder + PathDelim, TargetX + System.Copy(SubFolder, Length(SourceX) + 1, MaxInt) + PathDelim)
      then EXIT(TRUE);
    if NOT HasLink then EXIT(FALSE);

    if holdsLinkedFile(SourceX) then EXIT(TRUE);
    for SubFolder in SubFolders do
      if holdsLinkedFile(SubFolder + PathDelim) then EXIT(TRUE);
  FINALLY
    FreeAndNil(Sources);
  END;
  Result:= FALSE;
end;
{$WARN SYMBOL_PLATFORM ON}
{$ENDIF}


{ TRUE when a part of FromFolder would be copied into FromFolder itself, although ToFolder lies outside it. Three ways:
  - ToFolder holds FromFolder. Move D:\Photos\Photos to D:\Photos: the subfolder D:\Photos\Photos\Photos is copied to D:\Photos\Photos,
    which is the source, and MoveFolder then deletes the source with that copy in it.
    It happens only when FromFolder holds a subfolder with the path that FromFolder itself has below ToFolder ('Photos' above).
  - ToFolder already holds a junction or a symbolic link into FromFolder, under the name of a subfolder of FromFolder.
  - ToFolder already holds a link to a FILE of FromFolder, under the name of a file of FromFolder (Windows only, see moveOverwritesSourceFile).
  Folders are compared by name and, on Windows, as the disk names the folders, as in moveTargetInsideSource. }
function moveCopiesIntoSource(CONST FromFolder, ToFolder: string): Boolean;
VAR Source, Target {$IFDEF MSWINDOWS}, SourceX, DiskSource, SubFolder, Dest {$ENDIF}: string;
    {$IFDEF MSWINDOWS} SubFolders: TStringDynArray; {$ENDIF}

  function landsInSource(CONST SourceName, TargetName: string): Boolean;
  begin
    if Length(SourceName) <= Length(TargetName) then EXIT(FALSE);
    {$IFDEF MSWINDOWS}
    if NOT guardSameOrInside(SourceName, TargetName) then EXIT(FALSE);
    {$ELSE}
    if NOT StartsStr(TargetName + PathDelim, SourceName) then EXIT(FALSE);
    {$ENDIF}
    Result:= System.SysUtils.DirectoryExists(ExtendedLengthPath(Source + PathDelim + System.Copy(SourceName, Length(TargetName) + 2, MaxInt)), FALSE);
  end;

begin
  Source:= ExcludeTrailingPathDelimiter(ExpandFileName(FromFolder));
  Target:= ExcludeTrailingPathDelimiter(ExpandFileName(ToFolder));
  {$IFDEF MSWINDOWS}
  { # By name }
  if landsInSource(guardComparable(Source, TRUE), guardComparable(Target, TRUE)) then EXIT(TRUE);

  { # As the disk names them. Only a destination subfolder that exists already can lead into Source.
      The extra element '*' makes guardFinalPath follow Dest to its end.
      FollowLink FALSE for the destination: with TRUE, a junction whose target another program has open for writing counts as missing }
  Result:= FALSE;
  if NOT System.SysUtils.DirectoryExists(ExtendedLengthPath(Source))      { TDirectory.GetDirectories raises on a missing folder; CopyFolder reports that one }
  OR NOT System.SysUtils.DirectoryExists(ExtendedLengthPath(Target), FALSE) then EXIT;
  DiskSource:= guardFinalPath(Source);
  if DiskSource = '' then EXIT;
  DiskSource:= guardComparable(DiskSource, TRUE);
  SourceX:= IncludeTrailingPathDelimiter(addExtendedPrefix(Source));      { The \\?\ form: see ListFilesOf }
  SubFolders:= TDirectory.GetDirectories(SourceX, TSearchOption.soAllDirectories, NIL);
  for SubFolder in SubFolders do
   begin
    Dest:= Target + PathDelim + System.Copy(SubFolder, Length(SourceX) + 1, MaxInt);
    if System.SysUtils.DirectoryExists(ExtendedLengthPath(Dest), FALSE)
    AND guardSameOrInside(guardComparable(guardFinalPath(Dest + PathDelim + '*'), FALSE), DiskSource)
    then EXIT(TRUE);
   end;
  Result:= moveOverwritesSourceFile(SourceX, Target, SubFolders);
  {$ELSE}
  Result:= landsInSource(Source, Target);
  {$ENDIF}
end;




{--------------------------------------------------------------------------------------------------
   DELETE FOLDER
--------------------------------------------------------------------------------------------------}
{ Empties a directory by deleting everything inside and recreating the empty folder.
  Deletes all files AND subfolders, then recreates the empty root folder.
  Deletes for good: nothing goes to the Recycle Bin. Use it only for a folder the program made itself (temp, cache, test).
  For the user's own files use RecycleItemSilent or RecycleItemShell (this unit), which send them to the Recycle Bin.
  On a drive that has none (DriveHasRecycleBin) they delete for good too.
  Works with UNC paths.
  Raises EProtectedFolder, before any file call, on a path that FolderDeleteRefusal refuses, and on a folder that is itself
  a junction or a symbolic link (its content belongs to another folder).
  A junction or symbolic link inside the folder is removed as a link; the files of its target survive (see deleteTreeNoLinks).

  IMPORTANT: the delete is asynchronous on Windows!
  The RemoveDirectory API marks directories for deletion on close, so the call may return before deletion actually completes.
  This function polls up to 6 seconds waiting for deletion.
  Raises exception if deletion times out or directory cannot be recreated.
  See: stackoverflow.com/questions/42809389 }
procedure EmptyDirectory(const Path: string);
CONST
  MaxWaitTime = 6000;  { Maximum time to wait for directory deletion (ms) }
VAR
  Folder, Ext: string;
  Stopwatch: TStopwatch;
  Recreated: Boolean;
begin
  CheckFolderDeletable(Path);
  Folder:= ExcludeTrailingPathDelimiter(ExpandFileName(Path));   { the same path the guard tested }
  Ext:= ExtendedLengthPath(Folder);   { a folder whose own path passes MAX_PATH is found only in the \\?\ form. Not Windows: Folder unchanged }

  if System.SysUtils.DirectoryExists(Ext) then
  begin
    {$IFDEF MSWINDOWS}
    if isLinkFolder(Ext)
    then RAISE EProtectedFolder.Create('EmptyDirectory refused "'+ Path+ '": the folder is a junction or a symbolic link, so its content belongs to another folder. Nothing was deleted.');
    deleteTreeNoLinks(Folder);
    {$ELSE}
    TDirectory.Delete(Folder, True);
    {$ENDIF}

    Stopwatch := TStopwatch.StartNew;
    while System.SysUtils.DirectoryExists(Ext) do
    begin
      Sleep(10);   // Time to wait between checks (in milliseconds)
      if Stopwatch.ElapsedMilliseconds >= MaxWaitTime then
        RAISE Exception.Create('EmptyDirectory - Directory deletion timed out after '+ IntToStr(MaxWaitTime)+ ' ms');
    end;

    if Ext = Folder
    then Recreated:= ForceDirectoriesB(Folder)
    else Recreated:= System.SysUtils.CreateDir(Ext);   { only the folder itself was deleted, so its parent still exists }
    if NOT Recreated
    then RAISE Exception.Create('EmptyDirectory - Cannot reconstruct directory!');
  end;
end;


{ DeleteFolder should be silent if folder not found.
  Deletes for good: nothing goes to the Recycle Bin. Use it only for a folder the program made itself (temp, cache, test).
  For the user's own files use RecycleItemSilent or RecycleItemShell (this unit), which send them to the Recycle Bin.
  On a drive that has none (DriveHasRecycleBin) they delete for good too.
  Works with UNC paths.
  Raises EProtectedFolder, before any file call, on a path that FolderDeleteRefusal refuses - also when that path does not exist.
  When the folder is itself a junction or a symbolic link, only the link is removed. On Windows also when the target of the link is gone.
  A junction or symbolic link inside the folder is removed as a link; the files of its target survive (see deleteTreeNoLinks). }
procedure DeleteFolder(CONST Path: string);
VAR Folder {$IFDEF MSWINDOWS}, Ext {$ENDIF}: string;
begin
  CheckFolderDeletable(Path);
  Folder:= ExcludeTrailingPathDelimiter(ExpandFileName(Path));   { the same path the guard tested }

  {$IFDEF MSWINDOWS}
  Ext:= ExtendedLengthPath(Folder);   { a folder whose own path passes MAX_PATH is found only in the \\?\ form }
  { FollowLink FALSE: a junction whose target is gone still counts as a folder, so the link is removed.
    With TRUE, System.SysUtils.DirectoryExists opens the target of the link, fails, and answers FALSE. }
  if NOT DirectoryExists(Ext, FALSE) then EXIT;
  if isLinkFolder(Ext)
  then RemoveDirectory(PChar(Ext))
  else deleteTreeNoLinks(Folder);
  {$ELSE}
  if NOT DirectoryExists(Folder) then EXIT;
  TDirectory.Delete(Folder, TRUE);
  {$ENDIF}
end;


{ Delete all empty folders / sub-folders (any sub level) under the provided "rootFolder". }
procedure RemoveEmptyFolders (CONST RootFolder: string);
var
  Dirs: TStringDynArray;
  SubDir: string;
begin
  Dirs:= TDirectory.GetDirectories(RootFolder, '*', TSearchOption.soAllDirectories);

  // Sort by length descending to delete deepest first
  TArray.Sort<string>(Dirs, TComparer<string>.Construct(
      function (const L, R: string): Integer
      begin
        Result := Length(R) - Length(L);
        if Result = 0
        then Result := CompareStr(R, L);
      end));

  for SubDir in Dirs do
    if TDirectory.IsEmpty(SubDir)
    then TDirectory.Delete(SubDir);
end;


{ Same as System.SysUtils.DeleteFile, but works better on FMX (says Gemini) }
function TryDeleteFile(CONST FileName: string): Boolean;
begin
  Result := False;
  try
    if TFile.Exists(FileName) then
    begin
      TFile.Delete(FileName);
      Result := True;
    end;
  except
    // Logic for actual errors (like "Access Denied") can go here
    Result := False;
  end;
end;




{$IFDEF MSWINDOWS}
{--------------------------------------------------------------------------------------------------
   RECYCLE BIN CHECKS
   What RecycleItemShell (below) checks before it calls SHFileOperation. They delete nothing.
   The drive check is ported from C:\Projects\Projects System\RecycleBin.exe\RecycleBin.dpr (noRecycleBinReason, isSubstDrive).
--------------------------------------------------------------------------------------------------}

{ Why the drive letter Letter ('R:') is not a real volume, or '' when it is one.
  A subst letter reports DRIVE_FIXED, so GetDriveType cannot tell it apart. QueryDosDevice returns the folder it points to
  with the \??\ prefix, while a real volume returns \Device\HarddiskVolumeN (measured with RecycleBin.exe).
  https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-querydosdevicew }
function dosDeviceRefusal(CONST Letter: string): string;
VAR Target: array[0..MAX_PATH] of Char;
begin
  if Winapi.Windows.QueryDosDevice(PChar(Letter), @Target[0], Length(Target)) = 0
  then EXIT('Windows does not know drive '+ Letter);   { fail closed }
  if Copy(string(PChar(@Target[0])), 1, 4) = '\??\'
  then EXIT('drive '+ Letter+ ' was made by subst');
  Result:= '';
end;


{ Why a delete of Path would not reach a Recycle Bin, or '' when it would. Deletes nothing. A relative Path is expanded first.
  A whitelist: only a drive letter of a fixed disk that is not made by subst passes, so a drive type nobody tested fails closed.
  Refused: a UNC path, a mapped network drive, a removable drive, a CD-ROM, a RAM disk, a subst letter, a letter Windows does not know.
  On such a drive SHFileOperation with FOF_ALLOWUNDO deletes for good and still returns success (measured on a subst drive with RecycleBin.exe).
  Not checked: a Recycle Bin that the user switched off, and an item larger than the Recycle Bin can hold.
  Drive types: https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-getdrivetypew
  The volume that holds a path, junctions and mounted folders followed, invalid trailing path elements ignored:
  https://learn.microsoft.com/en-us/windows/win32/api/fileapi/nf-fileapi-getvolumepathnamew }
function NoRecycleBinReason(CONST Path: string): string;
VAR
  Bare, Letter, Volume: string;
begin
  if Trim(Path) = '' then EXIT('the path is empty');
  Bare:= ExpandFileName(Path);
  if ((Copy(Bare, 1, 4) = '\\?\') OR (Copy(Bare, 1, 4) = '\\.\'))
  AND (Length(Bare) >= 6) AND (Bare[6] = DriveDelim)
  then Bare:= Copy(Bare, 5, MaxInt);

  { # A drive letter, nothing else }
  if (Length(Bare) < 3) OR NOT CharInSet(Bare[1], ['a'..'z', 'A'..'Z']) OR (Bare[2] <> DriveDelim) OR (Bare[3] <> PathDelim)
  then EXIT('the path is not on a drive letter: a network path or a device path');
  Letter:= Copy(Bare, 1, 2);

  { # The drive letter itself }
  Result:= dosDeviceRefusal(Letter);
  if Result <> '' then EXIT;
  if Winapi.Windows.GetDriveType(PChar(Letter + PathDelim)) <> DRIVE_FIXED
  then EXIT('drive '+ Letter+ ' is not a fixed disk (network, removable, CD-ROM or RAM disk)');

  { # The volume that really holds the path, behind a junction or a mounted folder }
  SetLength(Volume, Length(Bare) + MAX_PATH);
  if NOT Winapi.Windows.GetVolumePathName(PChar(Bare), PChar(Volume), Length(Volume))
  then EXIT('Windows cannot tell which volume holds the path');
  Volume:= IncludeTrailingPathDelimiter(string(PChar(Volume)));
  if (Length(Volume) = 3) AND (Volume[2] = DriveDelim) then
   begin
    Result:= dosDeviceRefusal(Copy(Volume, 1, 2));
    if Result <> ''
    then EXIT('the path leads to another drive: '+ Result);
   end;
  if Winapi.Windows.GetDriveType(PChar(Volume)) <> DRIVE_FIXED
  then EXIT('the path leads to '+ Volume+ ', which is not a fixed disk');

  Result:= '';
end;


function DriveHasRecycleBin(CONST Path: string): Boolean;
begin
  Result:= NoRecycleBinReason(Path) = '';
end;


{ Why RecycleItemShell (below) refuses ItemName, or '' when it accepts it. Deletes nothing.
  ItemName is one path, or several paths separated by #0 (the list form of SHFileOperation.pFrom). Empty pieces are skipped.
  One refused path refuses the whole list.
  Refused:
    - a list with no path in it;
    - a path with the \\?\ or \\.\ prefix: the SHFILEOPSTRUCT page says SHFileOperation fails on any path with the \\?\ prefix
      (RecycleBin.exe measured error code 124);
    - a path with a colon after the drive part, which is a stream name (C:\Users\Name::$INDEX_ALLOCATION is the profile itself);
    - a folder that FolderDeleteRefusal refuses, and a folder that is itself a junction or a symbolic link
      (EmptyDirectory refuses such a folder too; what the Shell recycles then is not tested);
    - a wildcard (* or ?) outside the file name ("unpredictable results", Microsoft), and a wildcard whose folder
      FolderDeleteRefusal refuses (C:\Users\Name\*) or is itself a junction or a symbolic link (D:\Work\Link\*).
  The drive is not checked: on a drive with no Recycle Bin (NoRecycleBinReason) the caller decides; RecycleItemShell then deletes for good.
  A FILE is not given to FolderDeleteRefusal, which would refuse a file directly under a drive root.
  A path that does not exist is not refused: SHFileOperation then fails, and RecycleItemShell returns FALSE.
  PathList receives the accepted paths, each one expanded to a full path, without a trailing backslash, and ended with #0,
  plus the second #0 that ends the list. Microsoft: "If pFrom is set to a file name without a full path, deleting the file
  with FO_DELETE does not move it to the Recycle Bin, even if the FOF_ALLOWUNDO flag is set."
  https://learn.microsoft.com/en-us/windows/win32/api/shellapi/ns-shellapi-shfileopstructw }
function RecycleItemRefusal(CONST ItemName: string; OUT PathList: string): string;
VAR
  Piece, Full, Folder, Reason: string;
  i, Start: Integer;
begin
  PathList:= '';
  Start:= 1;
  for i:= 1 to Length(ItemName) + 1 do
    if (i > Length(ItemName)) OR (ItemName[i] = #0) then
     begin
      Piece:= Copy(ItemName, Start, i - Start);
      Start:= i + 1;
      if Trim(Piece) = '' then Continue;

      Full:= ExpandFileName(Piece);
      if Length(Full) > 3                                 { 'C:\' keeps its backslash: 'C:' alone names the current folder of drive C }
      then Full:= ExcludeTrailingPathDelimiter(Full);

      if (Copy(Full, 1, 4) = '\\?\') OR (Copy(Full, 1, 4) = '\\.\') then
       begin
        PathList:= '';
        EXIT('"'+ Full+ '": SHFileOperation does not accept the \\?\ or \\.\ prefix');
       end;

      { # A stream name (C:\Users\Name::$INDEX_ALLOCATION is the profile itself): a colon after the drive part.
          FolderDeleteRefusal refuses a folder of that shape. This test also refuses a name that Windows does not report as a folder,
          which would take the file route below and never reach the folder guard }
      if Pos(DriveDelim, Full, 3) > 0 then
       begin
        PathList:= '';
        EXIT('"'+ Full+ '": a stream name: a colon after the drive');
       end;

      { # Wildcards: the folder whose content they name gets the folder guard }
      Reason:= '';
      if (Pos('*', Full) > 0) OR (Pos('?', Full) > 0) then
       begin
        Folder:= ExtractFileDir(Full);
        if (Pos('*', Folder) > 0) OR (Pos('?', Folder) > 0)
        then Reason:= 'a wildcard outside the file name'
        else
         begin
          Reason:= FolderDeleteRefusal(Folder);
          if (Reason = '') AND isLinkFolder(Folder)   { the same rule as for a folder that is itself a link, below: its content belongs to another folder }
          then Reason:= 'a junction or a symbolic link';
          if Reason <> ''
          then Reason:= 'the wildcard names the content of '+ Folder+ ', which is '+ Reason;
         end;
       end
      else
        { # Folders. The RTL routine, not DirectoryExists of this unit, which answers FALSE for a path ending in a space and would skip the guard.
            FollowLink FALSE: with TRUE the RTL opens a link with GENERIC_READ, so a junction that denies reading (C:\Documents and Settings)
            would count as a file and skip the folder guard }
        if System.SysUtils.DirectoryExists(Full, FALSE) then
         begin
          Reason:= FolderDeleteRefusal(Full);
          if (Reason = '') AND isLinkFolder(Full)
          then Reason:= 'the folder is a junction or a symbolic link';
         end;

      if Reason <> '' then
       begin
        PathList:= '';
        EXIT('"'+ Full+ '": '+ Reason);
       end;

      PathList:= PathList+ Full+ #0;
     end;

  if PathList = ''
  then EXIT('the item name holds no path');

  PathList:= PathList+ #0;
  Result:= '';
end;


function RecycleItemRefusal(CONST ItemName: string): string;
VAR PathList: string;
begin
  Result:= RecycleItemRefusal(ItemName, PathList);
end;



{--------------------------------------------------------------------------------------------------
   DELETE FILE/FOLDER TO RECYCLE BIN
   Deletes a file or folder to the Recycle Bin using Windows Shell API (SHFileOperation).

   Parameters:
     ItemName        - The file or folder to delete, or several of them separated by #0. Cannot be empty.
                       A relative path is expanded to a full path first.
     OwnerWnd        - The window that owns the Shell's dialogs (confirmation, progress, errors). May be 0.
                       A VCL program passes its main window: RecycleItem (LightVcl.Common.IO) does that.
     DeleteToRecycle - If True, moves to Recycle Bin (FOF_ALLOWUNDO). If False, permanently deletes.
     ShowConfirm     - If True, shows Windows confirmation dialog before deletion.
     TotalSilence    - If True, suppresses all UI (FOF_NO_UI) including progress dialogs and errors.
                       Takes precedence over ShowConfirm.

   Returns: True if deletion succeeded, False otherwise.

   Deletes nothing, logs the reason and returns False when RecycleItemRefusal (LightCore.IO) refuses ItemName:
   a protected folder (FolderDeleteRefusal), a folder that is a junction, a wildcard over a protected folder.
   One refused path refuses the whole list. To show the user why, call RecycleItemRefusal first.
   On a drive with no Recycle Bin (DriveHasRecycleBin is False: a network path, a removable drive, a subst drive)
   SHFileOperation deletes for good and still reports success. RecycleItemShell deletes there too, and logs a warning.
   A caller that must ask the user first calls DriveHasRecycleBin before RecycleItemShell.
   Not checked: a Recycle Bin that the user switched off, and an item larger than the Recycle Bin can hold. Windows deletes such an item for good.
   For these two the call passes FOF_WANTNUKEWARNING, except with TotalSilence and while TAppDataCore.Unattended is True.
   By the documentation of Microsoft, Windows then asks before it deletes for good. [UNVERIFIED]: never tested with such a Recycle Bin or such an item.
   On a network path the flag changes nothing: Windows asks only when ShowConfirm is True.
--------------------------------------------------------------------------------------------------}
function RecycleItemShell(CONST ItemName: string; OwnerWnd: HWND; CONST DeleteToRecycle, ShowConfirm, TotalSilence: Boolean): Boolean;
VAR
   SHFileOpStruct: TSHFileOpStruct;
   PathList, Refusal, Path, NoBin: string;
   i, Start: Integer;
begin
 if ItemName = ''
 then raise Exception.Create('RecycleItem: ItemName parameter cannot be empty');

 Refusal:= RecycleItemRefusal(ItemName, PathList);
 if Refusal <> '' then
  begin
   AppDataCore.LogWarn('RecycleItem refused '+ Refusal+ '. Nothing was deleted.');
   EXIT(FALSE);
  end;

 { # A path on a drive with no Recycle Bin is deleted for good: the log says so }
 if DeleteToRecycle then
  begin
   Start:= 1;
   for i:= 1 to Length(PathList) do
    if PathList[i] = #0 then
     begin
      Path:= Copy(PathList, Start, i - Start);
      Start:= i + 1;
      if Path = '' then Continue;    { The second #0 that ends the list }
      NoBin:= NoRecycleBinReason(Path);
      if NoBin <> ''
      then AppDataCore.LogWarn('RecycleItem: "'+ Path+ '" will be deleted for good, not recycled: '+ NoBin);
     end;
  end;

 FillChar(SHFileOpStruct, SizeOf(SHFileOpStruct), #0);

 SHFileOpStruct.wnd              := OwnerWnd;
 SHFileOpStruct.wFunc            := FO_DELETE;
 { pFrom requires double-null termination: each path ends with #0, and a second #0 ends the list. RecycleItemRefusal built PathList in that form. }
 SHFileOpStruct.pFrom            := PChar(PathList);
 SHFileOpStruct.pTo              := NIL;
 SHFileOpStruct.hNameMappings    := NIL;

 if DeleteToRecycle
 then SHFileOpStruct.fFlags:= SHFileOpStruct.fFlags OR FOF_ALLOWUNDO;

 { Partially overrides FOF_NOCONFIRMATION: learn.microsoft.com/en-us/windows/win32/api/shellapi/ns-shellapi-shfileopstructw }
 if DeleteToRecycle AND NOT TotalSilence AND NOT TAppDataCore.Unattended
 then SHFileOpStruct.fFlags:= SHFileOpStruct.fFlags OR FOF_WANTNUKEWARNING;

 if TotalSilence
 then SHFileOpStruct.fFlags:= SHFileOpStruct.fFlags OR FOF_NO_UI
 else
   if NOT ShowConfirm
   then SHFileOpStruct.fFlags:= SHFileOpStruct.fFlags OR FOF_NOCONFIRMATION;

 { SHFileOperation returns 0 (success) even when the user pressed 'No' in the confirmation dialog.
   The abort is reported separately in fAnyOperationsAborted. See learn.microsoft.com/en-us/windows/win32/api/shellapi/nf-shellapi-shfileoperationa }
 Result:= (SHFileOperation(SHFileOpStruct) = 0) AND NOT SHFileOpStruct.fAnyOperationsAborted;
end;


{ RecycleItemShell with no owner window and no dialog ever (FOF_NO_UI): no confirmation, no progress, no error box.
  The form for library and console code, which cannot know whether a user sits in front of the screen.
  DeleteToRecycle FALSE deletes for good. Raises on an empty ItemName; returns FALSE on a refused ItemName (see RecycleItemShell). }
function RecycleItemSilent(CONST ItemName: string; CONST DeleteToRecycle: Boolean= TRUE): Boolean;
begin
  Result:= RecycleItemShell(ItemName, 0, DeleteToRecycle, FALSE, TRUE);
end;



{--------------------------------------------------------------------------------------------------
   REPLACE A FOLDER
   Windows only: the check for junctions (guardFinalPathOfFolder) has no body for another platform yet, and without it the delete could take files of the source.
--------------------------------------------------------------------------------------------------}

{ Why ReplaceFolder refuses the two folders, or '' when it accepts them. Changes nothing on disk.
  The folders are compared by name, and again as the disk names them. Two cases that only the second comparison finds, and where the delete of the old folder would take files of the source:
    - the source is a junction to the 8.3 short name of the destination: a renamed folder keeps its short name, so the junction still leads to it;
    - the source is a junction to a folder that holds the destination. }
function ReplaceFolderRefusal(CONST FromFolder, ToFolder: string): string;
VAR DiskFrom, DiskTo: string;
begin
  if NOT DirectoryExists(FromFolder)
  then EXIT('The source folder does not exist: '+ FromFolder);

  if IsSubfolder(ExpandFileName(FromFolder), ExpandFileName(ToFolder))
  then EXIT('One folder is the other one, or lies inside it: '+ FromFolder+ ' and '+ ToFolder);

  if NOT SameText(ExtractFileDrive(ExpandFileName(FromFolder)), ExtractFileDrive(ExpandFileName(ToFolder)))
  then EXIT('The two folders are on different drives: '+ FromFolder+ ' and '+ ToFolder);     { MoveFile cannot move a folder to another volume }

  DiskFrom:= guardFinalPathOfFolder(ExpandFileName(FromFolder));
  DiskTo  := guardFinalPathOfFolder(ExpandFileName(ToFolder));
  if (DiskFrom = '') OR (DiskTo = '')
  then EXIT('Windows cannot open one of the two folders: '+ FromFolder+ ' and '+ ToFolder);
  if IsSubfolder(DiskFrom, DiskTo)
  then EXIT('One folder is the other one, or lies inside it, under another name: '+ FromFolder+ ' ('+ DiskFrom+ ') and '+ ToFolder+ ' ('+ DiskTo+ ')');

  Result:= FolderDeleteRefusal(ToFolder);
  if Result <> ''
  then Result:= 'The destination folder cannot be deleted ('+ Result+ '): '+ ToFolder;
end;


{ FromFolder takes the place of ToFolder, which must exist. The old content of ToFolder is deleted for good.
  Nothing is deleted before the move succeeded: ToFolder gets another name, FromFolder gets the name of ToFolder, and only then the old folder is deleted.
  When a step fails, ToFolder gets its name back and an exception is raised.
  Both renames are one MoveFile call for the whole folder, so there is no half-moved folder. Windows refuses the call for another drive, and when a program holds a file of the folder open. }
procedure ReplaceFolder(CONST FromFolder, ToFolder: string);
VAR
  Source, Dest, OldDest, Msg: string;
  LastErr: DWORD;
  Moved: Boolean;
begin
  Msg:= ReplaceFolderRefusal(FromFolder, ToFolder);
  if Msg <> ''
  then raise Exception.Create('ReplaceFolder: '+ Msg);

  Source := ExcludeTrailingPathDelimiter(ExpandFileName(FromFolder));
  Dest   := ExcludeTrailingPathDelimiter(ExpandFileName(ToFolder));
  OldDest:= ExtendedLengthPath(Dest+ ' - old '+ TPath.GetGUIDFileName);     { The longer name can pass MAX_PATH }

  if NOT RenameFile(Dest, OldDest) then
    begin
      LastErr:= GetLastError;
      raise Exception.Create('ReplaceFolder: cannot rename the destination folder '+ Dest+ CRLFw+ SysErrorMessage(LastErr)+ CRLFw+ 'Nothing was moved, nothing was deleted.');
    end;

  { A junction whose target is gone can still be renamed to Dest, so the rename alone does not prove that the files of the source are there. DirectoryExists follows the junction }
  Moved:= FALSE;
  LastErr:= ERROR_PATH_NOT_FOUND;
  if DirectoryExists(Source) then
    begin
      Moved:= RenameFile(Source, Dest);
      LastErr:= GetLastError;
    end;

  if NOT Moved then
    begin
      Msg:= 'ReplaceFolder: cannot move '+ Source+ ' to '+ Dest+ CRLFw+ SysErrorMessage(LastErr)+ CRLFw;
      if RenameFile(OldDest, Dest)
      then raise Exception.Create(Msg+ 'Nothing was moved, nothing was deleted.')
      else raise Exception.Create(Msg+ 'Nothing was deleted. The destination folder has this name now: '+ OldDest);
    end;

  DeleteFolder(OldDest);
end;
{$ENDIF}











{--------------------------------------------------------------------------------------------------
   LIST FILES/FOLDERS
--------------------------------------------------------------------------------------------------}

{ Lists the subfolders of a folder.

  Parameters:
    aFolder          - The folder to search. May be relative or a UNC path
    ReturnFullPath   - True: aFolder, as the caller wrote it, plus the rest of the path, with a delimiter at the end.
                       False: only the folder names, without a delimiter, so a name can appear more than once
    DigSubdirectories- True: all levels. False: only the subfolders that are directly in aFolder

  Returns a TStringList that the CALLER MUST FREE. aFolder itself is not in it.
  Order: each folder is followed by its own subfolders.
  Hidden and system folders are listed. Junctions and symbolic links are listed, also when their target is gone, and followed.
  A subfolder over MAX_PATH is listed, but what lies below it is missing, unless aFolder has the \\?\ prefix (see addExtendedPrefix).

  Raises Exception when aFolder does not exist. }
function ListDirectoriesOf(CONST aFolder: string; CONST ReturnFullPath, DigSubdirectories: Boolean): TStringList;
VAR
  Root: string;
  i: Integer;
  {$IFNDEF MSWINDOWS}
  Paths: TArray<string>;
  {$ENDIF}

   { Parent ends in a delimiter. The paths that go into Result do not. A folder that cannot be read counts as empty }
   procedure addSubfoldersOf(CONST Parent: string);
   VAR
     Entry: TSearchRec;
     More: Boolean;
   begin
     if FindFirst(Parent+ '*', faAnyFile, Entry) <> 0 then EXIT;
     TRY
       REPEAT
         if ((Entry.Attr AND faDirectory) <> 0)
         AND (Entry.Name <> '.')
         AND (Entry.Name <> '..') then
          begin
           Result.Add(Parent+ Entry.Name);
           if DigSubdirectories
           then addSubfoldersOf(Parent+ Entry.Name+ PathDelim);
          end;
         More:= FindNext(Entry) = 0;
       UNTIL NOT More;
     FINALLY
       System.SysUtils.FindClose(Entry);
     END;
   end;

begin
 if NOT TDirectory.Exists(aFolder)
 then RAISE Exception.Create('Folder does not exist! '+ CRLFw+ aFolder);

 { '\', '/' and the ':' of a drive already separate the folder from the next name }
 Root:= aFolder;
 if NOT IsDelimiter(TPath.DirectorySeparatorChar+ TPath.AltDirectorySeparatorChar+ TPath.VolumeSeparatorChar, Root, Length(Root))
 then Root:= Root+ PathDelim;

 Result:= TStringList.Create;
 TRY
   addSubfoldersOf(Root);

   {$IFNDEF MSWINDOWS}
   { Windows gives the names of an NTFS folder in alphabetical order, other systems do not }
   Paths:= Result.ToStringArray;
   TArray.Sort<string>(Paths);
   Result.Clear;
   Result.AddStrings(Paths);
   {$ENDIF}

   for i:= 0 to Result.Count- 1 do
     if ReturnFullPath
     then Result[i]:= Result[i]+ PathDelim
     else Result[i]:= TPath.GetFileName(Result[i]);
 EXCEPT
   FreeAndNil(Result);
   RAISE;
 END;
end;


{ Lists both files and folders in aFolder (top-level only).
  ReturnFullPath=True returns full paths; False returns names only.
  Folders are trailed with path delimiter for identification.
  Caller must free the returned TStringList. }
function ListFilesAndFolderOf(CONST aFolder: string; CONST ReturnFullPath: Boolean): TStringList;
VAR
   i: Integer;
   s: string;
   List: system.Types.TStringDynArray;
   DirCount: Integer;
begin
 if NOT System.IOUtils.TDirectory.Exists (aFolder)
 then RAISE Exception.Create('Folder does not exist! '+ CRLFw+ aFolder);

 Result:= TStringList.Create;
 TRY
   { Add directories }
   List:= TDirectory.GetDirectories(aFolder, TSearchOption.soTopDirectoryOnly, NIL);
   for s in List
    DO Result.Add(Trail(s));  { Trail is mandatory for ExtractLastFolder to work properly }
   DirCount:= Result.Count;

   { Add files }
   SetLength(List, 0);
   List:= TDirectory.GetFiles (aFolder);
   for s in List DO
    if s <> ''
    then Result.Add(s);

   { Remove full path if requested }
   if NOT ReturnFullPath then
    begin
     { For directories, use ExtractLastFolder }
     for i:= 0 to DirCount-1 DO
       Result[i]:= ExtractLastFolder(Result[i]);
     { For files, use ExtractFileName }
     for i:= DirCount to Result.Count-1 DO
       Result[i]:= ExtractFileName(Result[i]);
    end;
 EXCEPT
   FreeAndNil(Result);   { Don't leak the list if GetDirectories/GetFiles raises (folder deleted mid-scan) }
   RAISE;
 END;
end;


{ Lists the files of a folder that match one or more file types.

  Parameters:
    aFolder          - The folder to search. May be relative or a UNC path
    FileType         - One or more masks, separated by ';' ('*.exe;*.bin'). Case is ignored. A space belongs to the mask.
                       '*' and '*.*' mean all files, also those without an extension. An empty mask fits no file
    ReturnFullPath   - True: aFolder, as the caller wrote it, plus the rest of the path. False: only the file names, so a name can appear more than once
    DigSubdirectories- True: also the files of all subfolders. False: only the files that are directly in aFolder
    ExcludeFolders   - Full paths of subfolders to skip, each with everything below it (nil = skip none). Never applied to aFolder itself

  Returns a TStringList that the CALLER MUST FREE.
  Order: the files of a folder, then its subfolders one by one, each followed by its own subfolders.
  Hidden and system files are listed. Junctions and symbolic links are followed; one whose target is gone is skipped in silence.
  A subfolder over MAX_PATH is listed too, and its files come back without the \\?\ prefix.

  Raises EFolderPathTooLong when aFolder has MAXPATH or more characters, and Exception when aFolder does not exist. }
function ListFilesOf(CONST aFolder, FileType: string; CONST ReturnFullPath, DigSubdirectories: Boolean; ExcludeFolders: TStrings= nil): TStringList;
VAR
  FileTypes: TStringDynArray;
  Masks: TObjectList<TMask>;              { The masks of FileTypes that were needed so far }
  Pending: TList<string>;                 { Subfolders still to read, relative to aFolder ('' = aFolder itself). The last one is read next }
  FileNames, SubNames: TList<string>;     { What the folder that was read last holds }
  DiskRoot, RelFolder, DiskFolder, ShownFolder, Name: string;
  i: Integer;

   { Folder + delimiter, unless Folder ends in one ('\', '/' or the ':' of a drive) }
   function openEnded(CONST Folder: string): string;
   begin
     Result:= Folder;
     if NOT IsDelimiter(TPath.DirectorySeparatorChar+ TPath.AltDirectorySeparatorChar+ TPath.VolumeSeparatorChar, Folder, Length(Folder))
     then Result:= Result+ PathDelim;
   end;

   { A mask is built when the first file gets to it. So an invalid mask raises only when a file is tested against it }
   function fitsFileType(CONST FileName: string): Boolean;
   VAR Nr: Integer;
   begin
     Result:= FALSE;
     Nr:= 0;
     while (Nr < Length(FileTypes)) AND NOT Result do
      begin
       if Nr = Masks.Count
       then Masks.Add(TMask.Create(FileTypes[Nr]));
       Result:= Masks[Nr].Matches(FileName);
       Inc(Nr);
      end;
   end;

   { TRUE when Folder is a line of ExcludeFolders or lies below one }
   function isExcluded(CONST Folder: string): Boolean;
   VAR Line, Start: string;
   begin
     Result:= FALSE;
     if ExcludeFolders = NIL then EXIT;
     for Line in ExcludeFolders do
      if Line <> '' then
       begin
        Start:= Copy(Trail(Folder), 1, Length(Trail(Line)));
        if SameFolder(Start, Line) then EXIT(TRUE);
       end;
   end;

   { Fills FileNames and SubNames. A folder that cannot be read counts as empty }
   procedure readFolder(CONST Folder: string);
   VAR
     Entry: TSearchRec;
     TakeFiles: Boolean;
   begin
     FileNames.Clear;
     SubNames.Clear;

     { FALSE for a link whose target another program holds open for writing: its own files are left out, its subfolders are not.
       CopyFolder relies on it: it counts such a link as one failure (linkHeldOpen).
       Not DirectoryExists of this unit: that one refuses a folder whose name ends in a space, and MoveFolder would lose its files. }
     TakeFiles:= System.SysUtils.DirectoryExists(Folder);

     if FindFirst(openEnded(Folder)+ '*', faAnyFile, Entry) = 0 then
       TRY
         REPEAT
           if (Entry.Attr AND faDirectory) = 0
           then
            begin
             if TakeFiles AND fitsFileType(Entry.Name)
             then FileNames.Add(Entry.Name);
            end
           else
             if DigSubdirectories AND (Entry.Name <> '.') AND (Entry.Name <> '..')
             then SubNames.Add(Entry.Name);
         UNTIL FindNext(Entry) <> 0;
       FINALLY
         System.SysUtils.FindClose(Entry);
       END;

     {$IFNDEF MSWINDOWS}
     FileNames.Sort;     { Windows gives the names of an NTFS folder in alphabetical order, other systems do not }
     {$ENDIF}
   end;

begin
 if Length(aFolder) >= MAXPATH
 then RAISE EFolderPathTooLong.Create('Path is longer than '+ IntToStr(MAXPATH)+ ' characters!');

 if NOT TDirectory.Exists(aFolder)
 then RAISE Exception.Create('Folder does not exist! '+ CRLFw+ aFolder);

 { The \\?\ form, because a subfolder can be over MAX_PATH. It needs the complete path }
 if DigSubdirectories
 then DiskRoot:= addExtendedPrefix(ExpandFileName(aFolder))
 else DiskRoot:= aFolder;

 { A device path (\\.\C:\...) has no such form. An empty list would tell the caller that the folder holds no files }
 if NOT System.SysUtils.DirectoryExists(DiskRoot)
 then RAISE Exception.Create('Folder does not exist! '+ CRLFw+ DiskRoot);

 FileTypes:= SplitString(FileType, ';');
 for i:= 0 to High(FileTypes) do
   if FileTypes[i] = '*.*'
   then FileTypes[i]:= '*';     { For System.Masks, '*.*' asks for a dot in the name }

 Masks    := NIL;
 Pending  := NIL;
 FileNames:= NIL;
 SubNames := NIL;
 Result   := TStringList.Create;
 TRY
  TRY
   Masks    := TObjectList<TMask>.Create;
   Pending  := TList<string>.Create;
   FileNames:= TList<string>.Create;
   SubNames := TList<string>.Create;

   Pending.Add('');
   while Pending.Count > 0 do
    begin
     RelFolder:= Pending.Last;
     Pending.Delete(Pending.Count- 1);

     if RelFolder = '' then
      begin
       DiskFolder := DiskRoot;
       ShownFolder:= openEnded(aFolder);
      end
     else
      begin
       DiskFolder := Trail(DiskRoot)+ RelFolder;
       ShownFolder:= Trail(aFolder)+ RelFolder+ PathDelim;
       RelFolder  := RelFolder+ PathDelim;
      end;

     readFolder(DiskFolder);

     for Name in FileNames do
       if ReturnFullPath
       then Result.Add(ShownFolder+ Name)
       else Result.Add(Name);

     { Backwards, so that the first subfolder is read next }
     for i:= SubNames.Count- 1 downto 0 do
       if NOT isExcluded(Trail(aFolder)+ RelFolder+ SubNames[i])
       then Pending.Add(RelFolder+ SubNames[i]);

     {$IFNDEF MSWINDOWS}
     Pending.Sort;       { Folders in the order of their whole path }
     Pending.Reverse;
     {$ENDIF}
    end;
  FINALLY
   FreeAndNil(SubNames);
   FreeAndNil(FileNames);
   FreeAndNil(Pending);
   FreeAndNil(Masks);
  END;
 EXCEPT
   FreeAndNil(Result);
   RAISE;
 END;
end;



{ COUNT FILES }
{$WARN SYMBOL_PLATFORM OFF}
function CountFilesInFolder(CONST Path: string; CONST SearchSubFolders, CountHidden: Boolean): Cardinal;  // Works with UNC paths
var
  StrArray     : system.Types.TStringDynArray;
  SearchOption : System.IOUtils.TSearchOption;
  Predicate    : TDirectory.TFilterPredicate;
begin
  if SearchSubFolders
  then SearchOption:= System.IOUtils.TSearchOption.soAllDirectories
  else SearchOption:= System.IOUtils.TSearchOption.soTopDirectoryOnly;

  Predicate:= function(const Path: string; const SearchRec: TSearchRec): Boolean
               begin
                 {$IFDEF MSWINDOWS}
                 Result:= CountHidden OR ((SearchRec.Attr and faHidden) = 0);
                 {$ELSE}
                 { Unix-based systems: Files starting with '.' are considered hidden }
                 Result:= CountHidden OR (SearchRec.Name = '') OR (SearchRec.Name[1] <> '.');
                 {$ENDIF}
               end;

  if CountHidden
  then StrArray := System.IOUtils.TDirectory.GetFiles( Path, '*', SearchOption )              { Note: Raises exception here is path not found or UNC drive offline }
  else StrArray := System.IOUtils.TDirectory.GetFiles( Path, '*', SearchOption, Predicate);

  Result:= length(StrArray);
end;
{$WARN SYMBOL_PLATFORM On}













{$IFDEF MSWINDOWS}
{--------------------------------------------------------------------------------------------------
   FILE LOCKING TESTS

   These functions test whether a file can be opened with specific access modes.
   They work by attempting to open the file with exclusive access (share mode = 0).
--------------------------------------------------------------------------------------------------}

{ Tests if a file is locked for read+write access.
  Returns True if the file cannot be opened with GENERIC_READ + GENERIC_WRITE.
  Returns False if: file doesn't exist, or file can be opened exclusively.
  Use case: Check before attempting to modify a file that might be in use. }
function FileIsLockedRW(CONST FileName: string): Boolean;
VAR hFileRes: THandle;   { Not HFILE: HFILE is a 32-bit LongWord, while CreateFile returns THandle, which is 64-bit on Win64 }
begin
 if NOT FileExists(FileName) then EXIT(FALSE);  { Non-existent files aren't "locked" }

 hFileRes:= CreateFile(PChar(FileName), GENERIC_READ OR GENERIC_WRITE, 0, NIL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
 Result:= (hFileRes = INVALID_HANDLE_VALUE);
 if NOT Result then CloseHandle(hFileRes);
end;


{ Tests if a file is locked for read access.
  Returns True if the file cannot be opened with GENERIC_READ.
  Raises Exception if the file doesn't exist.
  Use case: Check if a file can be read (e.g., before backup operations). }
function FileIsLockedR(CONST FileName: string): Boolean;
VAR hFileRes: THandle;   { Not HFILE: see FileIsLockedRW }
begin
 if NOT FileExists(FileName)
 then raise Exception.Create('FileIsLockedR: File does not exist!' + CRLFw + FileName);

 hFileRes:= CreateFile(PChar(FileName), GENERIC_READ, 0, NIL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
 Result:= (hFileRes = INVALID_HANDLE_VALUE);
 if NOT Result then CloseHandle(hFileRes);
end;


TYPE
  { THandleStream does not close its handle }
  TOwnedHandleStream = class(THandleStream)
  public
    destructor Destroy; override;
  end;

destructor TOwnedHandleStream.Destroy;
begin
  FileClose(Handle);
  inherited Destroy;
end;


{ Opens an existing file to read and write. The caller frees the stream, which closes the file.
  While the stream lives, other programs can read the file but not write it. So a program can read a file, change the text and write it back, and no other program can write in between.
  When another program holds the file, it tries again every 20 ms, for WaitMs milliseconds at most. WaitMs = 0: one try.
  Raises EStreamError with the reason of Windows when the time is over, and at once for every other failure (no such file, no right to write).
  It blocks the thread meanwhile: use a short WaitMs in the main thread. }
function OpenFileWaiting(CONST FileName: string; WaitMs: Cardinal): THandleStream;
VAR
  Handle: THandle;
  Error: Cardinal;
  Start: UInt64;
begin
  Start:= GetTickCount64;
  repeat
    Handle:= FileOpen(FileName, fmOpenReadWrite OR fmShareDenyWrite);
    if Handle <> INVALID_HANDLE_VALUE then EXIT(TOwnedHandleStream.Create(Handle));
    Error:= GetLastError;
    if (Error <> ERROR_SHARING_VIOLATION) OR (GetTickCount64 - Start >= WaitMs)
    then raise EStreamError.Create('Cannot open the file ' + FileName + ': ' + SysErrorMessage(Error));
    Sleep(20);
  until FALSE;
end;


{ Tests if FileName can be created, or overwritten if it already exists.
  Existing files are probed by opening them for write access WITHOUT modifying them. }
function CanCreateFile(const FileName: String): Boolean;
VAR Handle: THandle;
begin
  if FileExists(FileName)
  then
    begin
      { Do NOT probe an existing file via CanWriteToFolder: its CREATE_ALWAYS + FILE_FLAG_DELETE_ON_CLOSE would truncate the file and then delete it! }
      Handle:= CreateFile(PChar(FileName), GENERIC_WRITE, 0, NIL, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, 0);
      Result:= Handle <> INVALID_HANDLE_VALUE;
      if Result then CloseHandle(Handle);
    end
  else Result:= CanWriteToFolder(ExtractFilePath(FileName), ExtractFileName(FileName));
end;



{--------------------------------------------------------------------------------------------------
   FOLDER WRITE ACCESS TESTS
--------------------------------------------------------------------------------------------------}

{--------------------------------------------------------------------------------------------------
   Tests if the application can write files to a folder.

   Works by attempting to create a temporary file with FILE_FLAG_DELETE_ON_CLOSE,
   which is automatically deleted when the handle is closed.

   Parameters:
     Folder   - The folder path to test. Trailing backslash is added automatically.
     FileName - Name for the temporary test file. Default is 'TempFile.Delete.Me'.
                WARNING: If a file with this name exists, it will be OVERWRITTEN and then DELETED on close!

   Returns: True if file creation succeeded (folder is writable), False otherwise.
--------------------------------------------------------------------------------------------------}
function CanWriteToFolder(CONST Folder: string; const FileName: String = 'TempFile.Delete.Me'): Boolean;
VAR
  Handle: THandle;
begin
  Handle:= Winapi.Windows.CreateFile(
             PChar(Trail(Folder) + FileName),
             GENERIC_READ or GENERIC_WRITE,
             0,                                           { Exclusive access }
             nil,
             CREATE_ALWAYS,                               { Overwrite if exists }
             FILE_ATTRIBUTE_TEMPORARY or FILE_FLAG_DELETE_ON_CLOSE,
             0);

  Result:= Handle <> INVALID_HANDLE_VALUE;
  if Result
  then Winapi.Windows.CloseHandle(Handle);
end;
{$ENDIF}







{--------------------------------------------------------------------------------------------------
   DRIVES
--------------------------------------------------------------------------------------------------}
function DriveProtected(CONST Drive: Char):  Boolean;                                               { Attempt to create temporary file on specified drive. If created, the temporary file is deleted. see: http://stackoverflow.com/questions/15312704/gettempfilename-creates-an-empty-file }
{$IFDEF MSWINDOWS}
VAR
   Directory: string;
begin
 Directory := Drive + ':' + PathDelim + 'TestDrive002964982363';
 Result:= NOT ForceDirectoriesB(Directory);
 if NOT Result
 then RemoveDir(Directory);
END;
{$ELSE}
begin
 Result:= FALSE;     { No drive-letter concept on POSIX }
END;
{$ENDIF}


{$IFDEF MSWINDOWS}
{ TRUE for a whole drive or a whole network share: 'C:', 'C:\', '\\server\share\'. The disk is not read.
  An empty text gives TRUE too: for a caller that is about to search or empty a folder, "no folder" is as dangerous as a drive.
  The text is tested as written AND after ExpandFileName, which turns 'C:/', 'C:\\' and 'C:\Projects\..' into 'C:\'.
  The written form must stay: ExpandFileName('C:') gives the current folder of drive C, not its root. }
function IsDriveRoot(CONST Folder: string): Boolean;
VAR F, Expanded: string;
begin
  F:= ExcludeTrailingPathDelimiter(Trim(Folder));
  Result:= SameText(F, ExtractFileDrive(F));
  if NOT Result then
    begin
      Expanded:= ExcludeTrailingPathDelimiter(ExpandFileName(F));
      Result:= SameText(Expanded, ExtractFileDrive(Expanded));
    end;
end;
{$ENDIF}


{ Returns false if the drive letter is not in ['A'..'Z'] }
function ValidDriveLetter(CONST Drive: Char): Boolean;
begin
 Result:= CharInSet(Upcase(Drive), ['A'..'Z']);
end;








{--------------------------------------------------------------------------------------------------
   DRIVE - Conversion
--------------------------------------------------------------------------------------------------}

{ Returns #0 for invalid or network paths.
  POSIX has no drive letters — always returns #0. }
function ExtractDriveLetter(CONST Path: string): char;
{$IFDEF MSWINDOWS}
VAR s: string;
begin
 Result:= #0;
 s:= ExtractFileDrive(Path);                                                                       { If the given path contains neither style of path prefix, the result is an empty string. }
 if s<> '' then
   if CharIsLetter(s[1])                                                                           { We don't accept network paths (\\) }
   then Result:= UpCase(s[1]);
end;
{$ELSE}
begin
 Result:= #0;
end;
{$ENDIF}


{ Converts the drive letter to the number of that drive. Example drive "A:" is 1 and drive "C:" is 3 }
function Drive2Byte(CONST Drive: char): Byte;
begin
 Result:= ORD( UpCase(Drive) )- ORD('A')+ 1;                                                       { 'A'=1, 'B'=2,  }
end;


{ Converts the drive number to the letter of that drive. Example drive 1 is "A:" floppy }
function Drive2Char(CONST DriveNumber: Byte): Char;
begin
 Result:= Char( DriveNumber+ ORD('A')- 1);                                                         { 'A'=1, 'B'=2,  }
end;


function GetLogicalDrives: TStringDynArray;
begin
 Result:= System.IOUtils.TDirectory.GetLogicalDrives;
end;











{--------------------------------------------------------------------------------------------------
   SHORTEN TEXT
--------------------------------------------------------------------------------------------------}

{ Shortens a long path/text by showing start and end with ellipsis in-between.
  Example: ShortenPath('c:\very\long\path\to\file.txt', 20) returns 'c:\very...file.txt'

  Also exists:
       FileCtrl.MinimizeName: Shortens for a given pixel width
       LightVcl.Common.EllipsisText.DrawStringEllipsis }
function ShortenPath(CONST LongPath: String; MaxChars: Integer): String;                                       //Old name: ShortenText
VAR TotalLength, FLength: Integer;
begin
  TotalLength:= Length(LongPath);
  if TotalLength > MaxChars then
  begin
   FLength:= (MaxChars Div 2) - 2;
   Result := system.COPY(LongPath, 1, fLength)
             + '...'
             + system.COPY(LongPath, TotalLength - fLength + 1, fLength);
   end
  else Result:= LongPath;
end;




end.
