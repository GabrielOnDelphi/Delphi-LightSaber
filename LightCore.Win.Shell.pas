UNIT LightCore.Win.Shell;

{$IFNDEF MSWINDOWS}
  {$MESSAGE FATAL 'LightCore.Win.Shell is Windows-only. Its package LightCore.Win builds for Win32 and Win64 only.'}
{$ENDIF}

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com

--------------------------------------------------------------------------------------------------------------

   Shell utilities:
     * Associate a program with a file type (for example when the user double click a jpg file, your program (image viewer) will start and show that image.
     * Add commands to the context menu (right click menu).
     * Create desktop shortcuts (when your app starts for the first time it can create a shortcut on the desktop so user can easily find it)
     * Restore the 'Show Desktop' icon of the Quick Launch bar
     * Register an uninstaller in Windows Programs and Features (Add/Remove Programs)
     * Ask Windows whether a program opens the links of a scheme (mailto:, https:, or the own scheme of a program)

   See also:
     LightCore.Shell.pas          - the taskbar, the program associated with a file type, the list of recent files of the taskbar button, IsApiFunctionAvailable
     LightVcl.Common.Shell.pas    - the file properties dialog, the Start menu, INF files, ExtractIconFromFile

   Windows-only unit, package LightCore.Win. Every routine works through the Windows registry, the COM shell link object (IShellLink) or a Windows shell folder, and the association routines notify Windows Explorer through SHChangeNotify. None of these exists off Windows, so a build for Android, macOS or iOS stops at the top of this unit with a fatal compiler message.
=============================================================================================================}

INTERFACE
USES
   Winapi.ShLwApi,   { First: it declares StrToInt and other names of the RTL }
   Winapi.Windows, Winapi.ShlObj, Winapi.ActiveX,
   System.Win.Registry, System.Win.ComObj, System.Classes, System.SysUtils;


{==================================================================================================
   FILE ASSOCIATION
==================================================================================================}
 function  AssociateWith       (CONST FileExtension, AsociationName: string; CONST ForAllUsers: Boolean= FALSE; {LogErrors: Boolean= FALSE; we always log} Notify: Boolean= TRUE): Boolean; { Associate a application with an extension. EXAMPLE: FileExtension:= '.txt' /  AsociationName:= 'Metapad'. A registry failure goes into AppDataCore's log. Nothing appears on screen }
 function  AssociationReset    (CONST FileExtension: string; CONST ForAllUsers: Boolean): Boolean;
TYPE
 { Asks Windows for one fact about the links of Scheme. Fact: an ASSOCSTR_ constant of Winapi.ShLwApi. Result: the HRESULT }
 TAssocQuery = reference to function(CONST Scheme: string; Fact: Cardinal; OUT Answer: string): HRESULT;

 function  HasLinkHandler      (CONST Scheme: string; Query: TAssocQuery): Boolean;                 { FALSE: no program of this PC opens the links of Scheme. Example: HasLinkHandler('mailto', AskWindows). It opens nothing }
 function  AskWindows          (CONST Scheme: string; Fact: Cardinal; OUT Answer: string): HRESULT;  { The Query for the real Windows. A test passes its own }

 procedure AssociateSelf_ShellMenu;                                                                 { A registry failure goes into AppDataCore's log. Nothing appears on screen }


{--------------------------------------------------------------------------------------------------
   CONTEXT MENU
-------------------------------------------------------------------------------------------------}
 function  AddContextMenu   (CONST CommandName, Extensions: string): Boolean;                       overload;
 procedure AddContextMenu   (CONST GUID: TGUID; CONST ShellExtDll, FileExt, UtilityName: string);   overload;
 procedure RemoveContextMenu(CONST GUID: TGUID; CONST FileExt, UtilityName: string);


{--------------------------------------------------------------------------------------------------
   DESKTOP: SHORTCUTS
--------------------------------------------------------------------------------------------------}
 procedure CreateShortcut          (CONST ShortCutName: string; OnDesktop: Boolean);
 procedure CreateShortcutEx        (CONST ShortCutName, ShortcutTo: string; OnDesktop: Boolean);    { Full parameters }
 procedure CreateShortcut_SendTo   (CONST ShortcutName : string);                                   { Add your application in the "Send To" menu and processing the file      http://delphi.about.com/od/adptips2006/qt/app2sendtomenu.htm }
 function  DeleteDesktopShortcut   (CONST ShortcutName: string): Boolean;
 function  DeleteStartMenuShortcut (CONST ShortcutName: string): Boolean;
 function  ExtractPathFromLnkFile  (CONST LnkFile: WideString): string;


{--------------------------------------------------------------------------------------------------
   DESKTOP: SCF
--------------------------------------------------------------------------------------------------}
 function  RestoreOriginalSCF_Association: Boolean;                                                 { Make 'Show Desktop' icon in Quick Launch to work again (to show desktop) }
 function  RemoveShowDesktopFile: Boolean;
 procedure RestoreShowDesktopFile;

 procedure AddUninstaller(CONST UninstallerExePath, ProductName: string);                           { Uninstaller= Full path to the EXE file that represents the uninstaller; ProductName= the uninstaller will be listed with this name. Keep it simple without special chars like '\'. Example: 'BioniX Wallpaper' }



IMPLEMENTATION
USES
   LightCore.Win.IO, LightCore.IO, LightCore.TextFile, LightCore.AppData, LightCore.Win.Registry, LightCore;



{--------------------------------------------------------------------------------------------------
                              LINKS (mailto:, https:)

   The question to Windows is the NAME of the program, not its command or its EXE:
     a program that is a Windows app package has a name but no command, and AssocQueryString answers "no association" for the other two.
     A program with an installer of the old kind has all three.
   https://learn.microsoft.com/en-us/windows/win32/api/shlwapi/nf-shlwapi-assocquerystringw
--------------------------------------------------------------------------------------------------}
function AskWindows(CONST Scheme: string; Fact: Cardinal; OUT Answer: string): HRESULT;
CONST
  ASSOCF_IS_PROTOCOL = $00001000;              { https://learn.microsoft.com/en-us/windows/win32/shell/assocf_str }
VAR
  Buffer: array[0..2047] of Char;
  Len: DWORD;
begin
  Answer:= '';
  Len   := Length(Buffer);
  Buffer[0]:= #0;
  Result:= AssocQueryStringW(ASSOCF_IS_PROTOCOL, Fact, PChar(Scheme), NIL, Buffer, @Len);
  if Result = S_OK
  then Answer:= Buffer;
end;


{ Only the clear answer "no association" and an EXE that is gone give FALSE. After any other fault the answer is TRUE, so that a caller still tries to open the link }
function HasLinkHandler(CONST Scheme: string; Query: TAssocQuery): Boolean;
CONST
  NO_ASSOCIATION = HRESULT($80070483);         { HRESULT_FROM_WIN32(ERROR_NO_ASSOCIATION) }
VAR Answer: string;
begin
  if Query(Scheme, ASSOCSTR_FRIENDLYAPPNAME, Answer) = NO_ASSOCIATION then EXIT(FALSE);

  { A program that was deleted by hand leaves its registry keys behind }
  Result:= (Query(Scheme, ASSOCSTR_EXECUTABLE, Answer) <> S_OK) OR (Answer = '') OR FileExists(Answer);
end;



{--------------------------------------------------------------------------------------------------
                              SHORTCUTS (LNK)
--------------------------------------------------------------------------------------------------}
{ Writes the shortcut LnkFile. A shortcut that Windows could not write goes into AppDataCore's log. }
procedure saveShortcut(CONST TargetExe, WorkFolder, LnkFile: string);
VAR
  Link: IShellLink;
  Answer: HRESULT;
begin
  Link:= CreateComObject(CLSID_ShellLink) as IShellLink;
  Link.SetArguments('');                                                                            { Example argument: 'C:\AUTOEXEC.BAT' }
  Link.SetPath(PChar(TargetExe));
  Link.SetWorkingDirectory(PChar(WorkFolder));

  Answer:= (Link as IPersistFile).Save(PChar(LnkFile), False);
  if Failed(Answer)
  then TAppDataCore.LogError('The shortcut was not written: '+ LnkFile+ '. '+ SysErrorMessage(Cardinal(Answer)));
end;


{ Creates a Windows shortcut (.lnk) file.
  ShortcutName: The name of the shortcut (without .lnk extension).
  ShortcutTo: The target path that the shortcut will point to.
  OnDesktop: TRUE places the shortcut on the Desktop, FALSE places it in the Start Menu.
  Note: CoInitialize must be called before this function. Application.Initialize does this automatically. }
procedure CreateShortcutEx(CONST ShortcutName, ShortcutTo: string; OnDesktop: Boolean);
var
  Directory: string;
begin
 Assert(ShortcutName <> '', 'ShortcutName cannot be empty!');
 Assert(ShortcutTo <> '', 'ShortcutTo cannot be empty!');

 if OnDesktop
 then Directory:= GetDesktopFolder
 else
  begin
   Directory:= GetStartMenuFolder;
   CreateDir(Directory);                                                                           {shortcut on start menu}
  end;

 saveShortcut(ShortcutTo, AppDataCore.AppFolder, Directory+ ShortcutName+ '.lnk');                 { Using AppFolder avoids issues when running from read-only media }
end;


procedure CreateShortcut(CONST ShortCutName: string; OnDesktop: Boolean);                          { OnDesktop:   1=Desktop  0=StartMenu }
begin
 CreateShortcutEx(ShortCutName, ParamStr(0), OnDesktop);
end;


{ Deletes a desktop shortcut. Provide only the name (without .lnk extension). }
function DeleteDesktopShortcut(CONST ShortcutName: string): Boolean;
begin
 Assert(ShortcutName <> '', 'ShortcutName cannot be empty!');
 Result:= DeleteFile(GetDesktopFolder+ ShortCutName+ '.lnk');
 {TODO: send a refresh signal to the desktop otherwise the icon is still drawn there }
end;


{ Deletes a Start Menu shortcut. Provide only the name (without .lnk extension). }
function DeleteStartMenuShortcut(CONST ShortcutName: string): Boolean;
begin
  Assert(ShortcutName <> '', 'ShortcutName cannot be empty!');
  Result:= DeleteFile(GetStartMenuFolder+ ShortcutName+ '.lnk');
end;



{--------------------------------------------------------------------------------------------------
  Add your application in the "Send To" menu of a file and load that file.

  Usage:
    1. On the FirstRun, call CreateShortcutIn(CSIDL_SENDTO, App_Name2) to add self to the 'SendTo' menu
    2. In TForm1.OnCreate do this:  if ParamCount > 0 then MessageInfo(ParamStr(1))

  From:
    http://delphi.about.com/od/adptips2006/qt/app2sendtomenu.htm
--------------------------------------------------------------------------------------------------}
procedure CreateShortcut_SendTo(CONST ShortcutName: string);
VAR
   Folder: string;
begin
 Assert(ShortcutName <> '', 'ShortcutName cannot be empty!');

 Folder:= GetSpecialFolder(CSIDL_SENDTO);
 if Folder = ''
 then raise Exception.Create('CreateShortcut_SendTo: Cannot resolve the SendTo folder path!');

 saveShortcut(ParamStr(0), ExtractFilePath(ParamStr(0)), Trail(Folder)+ ShortcutName+ '.lnk');
end;



{ Extracts the target path from a Windows shortcut (.lnk) file.
  Returns empty string if the file cannot be loaded or path cannot be extracted. }
function ExtractPathFromLnkFile(CONST LnkFile: WideString): String;
VAR
  ShellLink: IShellLink;
  FindData: TWin32FindData;
  Path: array[0..MAX_PATH] of Char;
begin
 Result:= '';
 if LnkFile = '' then EXIT;

 ShellLink:= CreateComObject(CLSID_ShellLink) as IShellLink;
 if (ShellLink as IPersistFile).Load(PWideChar(LnkFile), STGM_READ) = 0
 then
   if ShellLink.GetPath(Path, MAX_PATH, FindData, SLGP_SHORTPATH) = 0
   then Result:= Path;
end;



 

{-------------------------------------------------------------------------------------------------------------
   ASSOCIATE APP WITH A FILE TYPE

   ALSO SEE THIS:
       ms-help://embarcadero.rs_xe7/codeexamples/JumpListTest_(Delphi).html
-------------------------------------------------------------------------------------------------------------}

{ Let Windows Explorer know we added our file type }
procedure AssociationChanged;
begin
  SHChangeNotify(SHCNE_ASSOCCHANGED, SHCNF_IDLIST, nil, nil);
end;


 
{ If Notify= true then notify Windows
  Use dot in file extension. Ex: '.txt' }
function AssociateWith;
VAR
   FName: string;
   RootKey: HKEY;
CONST
   Path= '\Software\Classes\';
begin
 Result:= FALSE;

 Assert(FileExtension.Length > 0, 'FileExtension is empty!');
 Assert(FileExtension[1] = '.', 'FileExtension should start with dot!');
 Assert(Pos('*', FileExtension) = 0, 'Invalid file extension in AssociateWith!');

 { Both roots are combined with Path='\Software\Classes\' below.
   HKLM\Software\Classes  = per-machine associations (visible in the HKCR merged view).
   HKCU\Software\Classes  = per-user associations.
   Do NOT use HKEY_CLASSES_ROOT here: HKCR is itself the merged view of the two keys above, so HKCR + '\Software\Classes\.ext' would physically land in HKLM\Software\Classes\Software\Classes\.ext - a bogus nested path the shell never reads. }
 if ForAllUsers                      { On Windows 7 and up, you need admin rights to register a file type for all the machine users }
 then RootKey:= HKEY_LOCAL_MACHINE
 else RootKey:= HKEY_CURRENT_USER;

 FName:= System.Copy(FileExtension+ '_file', 2, MaxInt);

 TRY
   Result:=
     RegWriteString(RootKey, Path+ FileExtension, '', FName, TRUE) AND
     RegWriteString(RootKey, Path+ FName, '', AsociationName,  TRUE) AND
     RegWriteString(RootKey, Path+ FName+'\shell', '', 'open', TRUE) AND
     RegWriteString(RootKey, Path+ FName+'\shell\open\command', '', '"'+ ParamStr(0)+ '" "%L"', TRUE) AND  { The quotes: without them Windows guesses where an EXE path with a blank ends. Using %L instead of %1 gives the long path format instead of 8.3/DOS format }
     RegWriteString(RootKey, Path+ FName+'\DefaultIcon'       , '', ParamStr(0)+ ',0',    TRUE);

   if NOT Result
   then TAppDataCore.LogWarn('AssociateWith: cannot associate application with '+ FileExtension);
 EXCEPT
   on E: ERegistryException DO
     TAppDataCore.LogWarn('AssociateWith: cannot associate application with '+ FileExtension+ '. '+ E.Message);
   else RAISE;
 END;

 if Result AND Notify
 then AssociationChanged;
end;


{ Removes what AssociateWith wrote. Returns FALSE and changes nothing when the extension does not open with this program.
  Note: use dot in the file extension: '.txt'  }
function AssociationReset(CONST FileExtension: string; CONST ForAllUsers: Boolean): Boolean;
VAR
   FName: string;
   RootKey: HKEY;
   Reg: TRegistry;
   Info: TRegKeyInfo;
CONST
   Path= '\Software\Classes\';
begin
 Assert(FileExtension.Length > 0, 'FileExtension is empty!');
 Assert(FileExtension[1] = '.', 'FileExtension should start with dot!');

 if ForAllUsers
 then RootKey:= HKEY_LOCAL_MACHINE
 else RootKey:= HKEY_CURRENT_USER;

 FName:= System.Copy(FileExtension+ '_file', 2, MaxInt);

 Result:= SameText(RegReadString(RootKey, Path+ FileExtension, ''), FName)
      AND (PosInsensitive(ParamStr(0), RegReadString(RootKey, Path+ FName+'\shell\open\command', '')) > 0)
      AND RegDeleteValue(RootKey, Path+ FileExtension, '')               { Only the value: other programs keep their own data under the extension key }
      AND RegDeleteKey(RootKey, Path+ FName);

 if Result then
  begin
   Reg:= TRegistry.Create;
   TRY
     Reg.RootKey:= RootKey;
     if Reg.OpenKey(Path+ FileExtension, FALSE)
     AND Reg.GetKeyInfo(Info)
     AND (Info.NumSubKeys = 0)
     AND (Info.NumValues  = 0)
     then Reg.DeleteKey(Path+ FileExtension);
   FINALLY
     FreeAndNil(Reg);
   END;

   AssociationChanged;
  end;
end;


{ Add current application in the 'Open with' section of the 'File Properties' popup menu that appears when we right click a file in Explorer }
procedure AssociateSelf_ShellMenu;
begin
 TRY
  VAR Reg:= TRegistry.Create;
  TRY
    Reg.RootKey:= HKEY_CLASSES_ROOT;
    Reg.OpenKey('*\Shell\Open with '+AppDataCore.AppName +'\Command', TRUE);
    Reg.WriteString('', '"'+ ParamStr(0)+ '" "%1"');
    Reg.CloseKey;
  FINALLY
    FreeAndNil(Reg);
  end;
 EXCEPT
   on E: ERegistryException DO
     TAppDataCore.LogError('AssociateSelf_ShellMenu: cannot associate application. '+ E.Message);
   else RAISE;
 END;
end;


{ Add current application in the 'properties' menu of this filetype.
  Example: AddContextMenu2('Open with '+ AppName, '.nfo') }
function AddContextMenu(CONST CommandName, Extensions: string): Boolean;
VAR
  extns: TStringList;
  Reg: TRegistry;
  name: string;
  command: string;
begin
  Result:= FALSE;
  Reg   := TRegistry.Create;
  extns := TStringList.Create;
  TRY
    Reg.RootKey := HKEY_CLASSES_ROOT;
    extns.CommaText := Extensions;
    command := '"' + ParamStr(0) + '" "%1"';                                   { Build the command string we want to store }

    TRY
      // Loop over extensions we can handle
      for var Extension in extns do
        // See if this extension is already known in HKCR
        if Reg.OpenKeyReadOnly ('\' + Extension) then
          begin
            name := Reg.ReadString ('');   // Get the name of this type
            if name <> '' then
              begin
                // If not blank, open this type's shell key, but don't create it.
                // A failed OpenKey leaves the extension key open, so without the shell key nothing may be created here: the command would land below the extension key.
                if Reg.OpenKey ('\' + name + '\shell', False) then
                 begin
                   Reg.Access := KEY_READ or KEY_WRITE;                                { Try to create a new key called command_name }
                   if Reg.OpenKey (CommandName, TRUE) then
                    begin
                      Reg.WriteString ('', '&' + CommandName);                         { The default value will be displayed in the context menu }
                      Reg.Access := KEY_READ or KEY_WRITE;
                      if Reg.OpenKey ('command', TRUE) then
                       begin
                         Reg.WriteString ('', command);                                { Write the command string as the default value }
                         Result:= TRUE;
                       end;
                    end;
                 end;
              end;
          end;

      EXCEPT
        on E: ERegistryException DO Result:= FALSE;
        else RAISE;
      END;
  FINALLY
    FreeAndNil(extns);
    FreeAndNil(Reg);
  END;
end;


{--------------------------------------------------------------------------------------------------
   SHELL EXTENSION
--------------------------------------------------------------------------------------------------}
{ Registers a shell extension DLL for the specified file type in the Windows context menu.
  GUID: The COM class GUID for the shell extension.
  ShellExtDll: Full path to the shell extension DLL.
  FileExt: The file extension to associate with (e.g., '.txt') or '*' for all files.
  UtilityName: Display name for the context menu handler. }
procedure AddContextMenu(CONST GUID: TGUID; CONST ShellExtDll, FileExt, UtilityName: string);
VAR
    Key: string;
    Rg: TRegistry;
    BufGUID: array [0..255] of WideChar;
    FileType: string;
begin
 Rg:= TRegistry.Create;
 TRY
   Rg.RootKey:= HKEY_CLASSES_ROOT;
   StringFromGUID2(GUID, BufGUID, Length(BufGUID));

   if NOT Rg.OpenKey(FileExt, False) then EXIT;

   { A file type that is empty or has no key: stop. CloseKey leaves no key open, and OpenKey('') opens the root itself, so 'shellex\...' would be created at the root of HKEY_CLASSES_ROOT. }
   if FileExt <> '*' then
   begin
     FileType:= Rg.ReadString('');
     Rg.CloseKey;
     if (FileType = '') OR NOT Rg.OpenKey(FileType, False) then EXIT;
   end;

   Key:= Format('shellex\ContextMenuHandlers\%s', [UtilityName]);
   Rg.OpenKey(Key, TRUE);
   Rg.WriteString('', BufGUID);
   Rg.CloseKey;

   Key:= Format('CLSID\%s', [BufGUID]);
   Rg.OpenKey(Key, True);
   Rg.WriteString('', UtilityName);
   Rg.OpenKey('InprocServer32', True);
   Rg.WriteString('', ShellExtDll);
   Rg.WriteString('ThreadingModel', 'Apartment');
   Rg.CloseKey;
 FINALLY
   FreeAndNil(Rg);
 END;
end;


{ Remove shell extension from the context menu }
procedure RemoveContextMenu(CONST GUID: TGUID; CONST FileExt, UtilityName: string);
VAR
  Key: string;
  BufGUID: array [0..255] of WideChar;
  FileType: string;
  Reg: TRegistry;
begin
  Reg:= TRegistry.Create(KEY_ALL_ACCESS);
  TRY
    Reg.RootKey:= HKEY_CLASSES_ROOT;
    StringFromGUID2(GUID, BufGUID, Length(BufGUID));
    FileType:= FileExt;

    if FileType <> '*' then
      begin
        if NOT Reg.OpenKey(FileExt, FALSE) then EXIT;
        FileType:= Reg.ReadString('');
        Reg.CloseKey;
      end;

    Key:= Format('%s\shellex\ContextMenuHandlers\%s', [FileType, UtilityName]);
    Reg.DeleteKey(Key);
    Key:= Format('CLSID\%s', [BufGUID]);
    Reg.DeleteKey(Key);
  FINALLY
    FreeAndNil(Reg);
  END;
end;


{--------------------------------------------------------------------------------------------------
   SCF 'SHOW DESKTOP' icon
--------------------------------------------------------------------------------------------------}
{ Restores the .scf file association to make 'Show Desktop' icon work in Quick Launch.
  Registry path: HKEY_CLASSES_ROOT\.scf = "SHCmdFile" }
function RestoreOriginalSCF_Association: Boolean;
begin
 Result:= RegWriteString(HKEY_CLASSES_ROOT, '.scf', '', 'SHCmdFile', TRUE);
 if Result
 then AssociationChanged;
end;


function RemoveShowDesktopFile: Boolean;
VAR ShowDesktopFilePath: string;
begin
 { GetSpecialFolder returns the path WITHOUT a trailing backslash (Trail is applied only when ForceFolder=TRUE) - without Trail the path would read '...\RoamingMicrosoft\...' }
 ShowDesktopFilePath:=
      Trail(GetSpecialFolder(CSIDL_APPDATA))
      +'Microsoft\Internet Explorer\Quick Launch\Show Desktop.scf';
 Result:= FALSE;
 if FileExists(ShowDesktopFilePath)
 then Result:= DeleteFile(ShowDesktopFilePath);
end;


procedure RestoreShowDesktopFile;
VAR
   ShowDesktopFilePath: string;
CONST
   ShowDesktopContent=
       '[Shell]'                + CRLFw+
       'Command=2'              + CRLFw+
       'IconFile=explorer.exe,3'+ CRLFw+
       '[Taskbar]'              + CRLFw+
       'Command=ToggleDesktop';
begin
 { Trail needed: GetSpecialFolder returns the path WITHOUT a trailing backslash }
 ShowDesktopFilePath:= Trail(GetSpecialFolder(CSIDL_APPDATA))+'Microsoft\Internet Explorer\Quick Launch\Show Desktop.scf';
 StringToFileA(ShowDesktopFilePath, ShowDesktopContent, woOverwrite);
end;


{ Registers an uninstaller in Windows Programs and Features (Add/Remove Programs).
  UninstallerExePath: Full path to the uninstaller EXE file.
  ProductName: Display name in the uninstall list. Avoid special chars like '\'. }
procedure AddUninstaller(CONST UninstallerExePath, ProductName: string);
begin
 Assert(UninstallerExePath <> '', 'UninstallerExePath cannot be empty!');
 Assert(ProductName <> '', 'ProductName cannot be empty!');

 RegWriteString(HKEY_CURRENT_USER, 'SOFTWARE\Microsoft\Windows\CurrentVersion\Uninstall\'+ ProductName, 'DisplayName', ProductName);
 RegWriteString(HKEY_CURRENT_USER, 'SOFTWARE\Microsoft\Windows\CurrentVersion\Uninstall\'+ ProductName, 'UninstallString', UninstallerExePath);
end;



end.
