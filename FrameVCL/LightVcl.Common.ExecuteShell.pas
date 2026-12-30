UNIT LightVcl.Common.ExecuteShell;

{=============================================================================================================
   SYSTEM - Execute Process (ShellExecute)

   2026.12.29
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
==============================================================================================================

   Execute processes using the ShellExecute/ShellExecuteEx API.

   ShellExecute vs CreateProcess:
      CreateProcess - More complex but provides full control over process creation, handles,
                      environment, and I/O redirection. Required for capturing stdout/stderr.
      ShellExecute  - Simpler API but limited control. Cannot capture output.
                      Supports file associations, URLs, mailto:, .lnk files.
                      Use ShellExecuteEx for more information about launched application.

   Functions:
      ExecuteFile          - Launch file using ShellExecute with error reporting
      ExecuteFileEx        - Launch file using ShellExecuteEx with process handle
      ExecuteFileAndWait   - Launch file and wait for completion using ShellExecuteEx
      ExecuteAsAdmin       - Launch with administrator elevation (runas verb)
      StartFile            - Start anything that Explorer opens. Gives the reason of a failure as a text, and the process ID

   Utility functions:
      ExecuteURL           - Open URL in default browser
      ExecuteSendEmail     - Open default email client with address
      ExecuteExplorer      - Open Windows Explorer at path
      ExecuteExplorerSelect - Open Explorer and select a specific file
      ExecuteControlPanel_ScreenRes - Open display settings

   For cross-platform see:
      Jedi.Execute - www.delphicorner.f9.co.uk/articles/wapi4.htm

   In this group:
     * LightVcl.Common.Shell.pas
     * LightVcl.Common.System.pas
     * LightVcl.Common.Window.pas
     * LightVcl.Common.WindowMetrics.pas
     * LightVcl.Common.ExecuteProc.pas
     * LightVcl.Common.ExecuteShell.pas

----------------------------------------------------------------------------------------------------
   NOTES:
     PARAMS needs to be in quotes: "c:\Test.doc". Use DoubleQuoteStr to quote the "Params" string.
     These routines can execute LNK files: "C:\Delphi3.lnk"
     Launching a process while the IDE option "Debug spawned processes" is active opens the
     "CPU assembly window" (seen on Win7).

   Object Verbs:
     The verbs available for an object are essentially the items that you find on an object's
     shortcut menu. To find which verbs are available, look in the registry under
     HKEY_CLASSES_ROOT\CLSID\{object_clsid\Shell\verb

   Commonly available verbs:
     edit       Launches an editor and opens the document for editing.
     find       Initiates a search starting from the specified directory.
     open       Launches an application. If this file is not an executable, its associated
                application is launched.
     print      Prints the document file.
     properties Displays the object's properties.
     runas      Launches an application as Administrator. User Account Control (UAC) will
                prompt the user for consent to run the application elevated or enter the
                credentials of an administrator account.

----------------------------------------------------------------------------------------------------

  Tester:
     c:\Projects\Testers\Tester Execute program (ShellExecute, CreateProcess)\

=============================================================================================================}

INTERFACE

USES
    WinApi.Windows, Winapi.ShellAPI, Winapi.ShlObj, System.SysUtils;


{ ShellExecute wrappers }

{ Executes a local file/program using ShellExecute. Supports .lnk files and document associations.
  For URLs use ExecuteURL instead. For folders use ExecuteExplorer.
  WindowState: SW_HIDE, SW_SHOWNORMAL, SW_SHOWMINIMIZED, SW_SHOWMAXIMIZED, etc.
  A missing file RAISES. Any other failure goes into AppDataCore's log, with nothing on screen. }
function ExecuteFile(CONST ExeFile: string; Params: string = '';
  WindowState: Integer = SW_SHOWNORMAL): Boolean;

{ Executes file using ShellExecuteEx.
  The process handle it opens is closed here, so the caller never sees it. To wait for the process use ExecuteFileAndWait.
  A missing file RAISES. Any other failure goes into AppDataCore's log, with nothing on screen. }
function ExecuteFileEx(CONST ExeFile: string; Params: string = '';
  WindowState: Integer = SW_SHOWNORMAL): Boolean;

{ Executes file and waits for completion.
  WaitTime: Maximum wait time in milliseconds, or INFINITE.
  A missing file RAISES. Returns FALSE only when ShellExecuteEx itself could not launch; a wait that times out still returns TRUE. }
function ExecuteFileAndWait(CONST ExeFile: string; Params: string = '';
  Hide: Boolean = FALSE; WaitTime: Cardinal = INFINITE): Boolean;

{ Executes file with administrator elevation (UAC prompt).
  A missing file RAISES. Returns TRUE if the user granted elevation and the process started, FALSE if the user cancelled the UAC prompt.
  Wait: returns only when that process has ended. No message is handled meanwhile, so the windows of the caller stand still. }
function ExecuteAsAdmin(CONST ExeFile: string; Params: string = ''; hWnd: HWND = 0; Wait: Boolean = FALSE): Boolean;


{ Starts everything that Explorer opens: a program, a .cmd, a .lnk, a document, a folder, a target such as shell:AppsFolder\...
  Returns '' when Windows started it, or when the user answered No to the administrator question. Else the reason from Windows, as a text for the user. Raises nothing, logs nothing, shows no message box.
  The verb is the default one of the file. An environment variable of this program is one of the started program too.
  Params:      a parameter with spaces must stand in quotes.
  StartFolder: '' = the current folder of this program. Windows ignores a folder that does not exist, and starts the file anyway.
  Window:      the owner of a question that Windows shows, or 0.
  ProcessId:   0 when Windows gave none, such as for a document that a running program opened. }
function StartFile(CONST FileName, Params, StartFolder: string; Window: HWND; OUT ProcessId: Cardinal): string;


{ ShellExecute utility functions }

{ The same as OpenURL in LightCore.Internet: opens a http, https, mailto or claude link, or a text that starts with 'www.' (as http). Refuses any other text, with a warning in AppDataCore's log. }
procedure ExecuteURL(URL: string);
procedure ExecuteSendEmail(EmailAddress: string);
procedure ExecuteExplorer(Path: string);
function  ExecuteExplorerSelect(FileName: string): Boolean;
procedure ExecuteControlPanel_ScreenRes;


IMPLEMENTATION

USES
   LightCore.IO, LightCore.AppData, LightCore.Internet, LightCore.Win.IO, LightVcl.Common.ExecuteProc;


CONST
   { ShellExecute returns value > 32 on success }
   SE_SUCCESS_THRESHOLD = 32;


{---------------------------------------------------------------------------------------------------------------
   ExecuteFile

   Parameters:
     Params       - Command line parameters. Put a path that contains spaces in quotes.
     WindowState  - Window display state (SW_SHOWNORMAL, SW_HIDE, SW_MINIMIZE, etc.)
                    See: http://msdn.microsoft.com/en-us/library/windows/desktop/ms633548

   Returns:
     True if execution succeeded (return value > 32)

   ShellExecute return codes (values <= 32 indicate failure):
     0  - Out of memory or resources
     2  - ERROR_FILE_NOT_FOUND
     3  - ERROR_PATH_NOT_FOUND
     5  - ERROR_ACCESS_DENIED
     8  - ERROR_NOT_ENOUGH_MEMORY
     26 - SE_ERR_SHARE (sharing violation)
     27 - SE_ERR_ASSOCINCOMPLETE (incomplete file association)
     28 - SE_ERR_DDETIMEOUT (DDE timeout)
     29 - SE_ERR_DDEFAIL (DDE transaction failed)
     30 - SE_ERR_DDEBUSY (DDE busy)
     31 - SE_ERR_NOASSOC (no application associated)
     32 - SE_ERR_DLLNOTFOUND

   Note: Does not work well with .scr files in config mode.
   See: https://stackoverflow.com/questions/46672282
---------------------------------------------------------------------------------------------------------------}
function ExecuteFile(CONST ExeFile: string; Params: string = ''; WindowState: Integer = WinApi.Windows.SW_SHOWNORMAL): Boolean;
VAR
   RetCode: HINST;   { ShellExecute returns HINST - pointer-width on Win64 (Winapi.ShellAPI). Integer here would truncate. }
   WorkingFolder, Msg: string;
begin
  if not FileExists(ExeFile) then raise Exception.Create('ExecuteFile: file not found: ' + ExeFile);

  WorkingFolder:= ExtractFilePath(ExeFile);

  { Using Pointer(Params) instead of PChar(Params) handles empty string correctly.
    See: http://stackoverflow.com/questions/3048188/shellexecute-not-working-from-ide-but-works-otherwise }
  RetCode:= ShellExecute(0, 'open', PChar(ExeFile), Pointer(Params), PChar(WorkingFolder), WindowState);
  Result:= RetCode > SE_SUCCESS_THRESHOLD;

  if NOT Result then
    begin
      case RetCode of
        { Legacy error codes }
        0  : Msg:= 'The operating system is out of memory or resources.';
        12 : Msg:= 'Application was designed for a different operating system.';
        13 : Msg:= 'Application was designed for MS-DOS 4.0.';
        15 : Msg:= 'Attempt to load a real-mode program.';
        16 : Msg:= 'Attempt to load a second instance of an application with non-readonly data segments.';
        19 : Msg:= 'Attempt to load a compressed application file.';
        20 : Msg:= 'Dynamic-link library (DLL) file failure.';

        { Standard error codes }
        SE_ERR_FNF            : Msg:= 'File not found: ' + ExeFile;
        SE_ERR_PNF            : Msg:= 'Path not found!';
        SE_ERR_OOM            : Msg:= 'Out of memory!';

        { ShellExecute-specific error codes }
        SE_ERR_SHARE          : Msg:= 'A sharing violation occurred!';
        SE_ERR_ASSOCINCOMPLETE: Msg:= 'The file name association is incomplete or invalid!';
        SE_ERR_DDETIMEOUT     : Msg:= 'The DDE transaction could not be completed because the request timed out!';
        SE_ERR_DDEFAIL        : Msg:= 'The DDE transaction failed!';
        SE_ERR_DDEBUSY        : Msg:= 'The DDE transaction could not be completed because other DDE transactions were being processed!';
        SE_ERR_NOASSOC        : Msg:= 'There is no application associated with the given file name extension!';
        SE_ERR_ACCESSDENIED   : Msg:= 'The operating system denied access! Do you have admin rights?';
        SE_ERR_DLLNOTFOUND    : Msg:= 'The specified DLL was not found!';
      else
        Msg:= 'ShellExecute error ' + IntToStr(RetCode);
      end;

      AppDataCore.LogError('ExecuteFile: '+ Msg);
    end;
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteFileEx

   Executes a file using ShellExecuteEx API, which provides more control and information
   than the basic ExecuteFile/ShellExecute.

   See: http://stackoverflow.com/questions/4295285/how-can-i-wait-for-a-command-line-program-to-finish
---------------------------------------------------------------------------------------------------------------}
function ExecuteFileEx(CONST ExeFile: string; Params: string = '';
  WindowState: Integer = SW_SHOWNORMAL): Boolean;
VAR
   ShellInfo: TShellExecuteInfo;
begin
  if not FileExists(ExeFile) then raise Exception.Create('ExecuteFileEx: file not found: ' + ExeFile);

  FillChar(ShellInfo, SizeOf(ShellInfo), 0);
  ShellInfo.cbSize:= SizeOf(ShellInfo);
  ShellInfo.fMask:= SEE_MASK_NOCLOSEPROCESS or SEE_MASK_FLAG_DDEWAIT;
  ShellInfo.Wnd:= GetActiveWindow;
  ShellInfo.lpVerb:= 'open';
  ShellInfo.lpParameters:= PChar(Params);
  ShellInfo.lpFile:= PChar(ExeFile);
  ShellInfo.nShow:= WindowState;

  Result:= ShellExecuteEx(@ShellInfo);

  if Result then
    begin
      { Close the process handle since we don't need to wait for it }
      if ShellInfo.hProcess <> 0
      then CloseHandle(ShellInfo.hProcess);
    end
  else
    TAppDataCore.LogError('ExecuteFileEx: '+ SysErrorMessage(GetLastError));
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteAsAdmin

   Executes a program with administrator elevation using the 'runas' verb.
   This will trigger a UAC (User Account Control) prompt on Vista and later.

   Parameters:
     hWnd    - Owner window handle for the UAC dialog (0 for no owner)
     Wait    - Wait for the end of the process. WaitForSingleObject: the user cannot use the windows of the caller meanwhile

   See: learn.microsoft.com/en-us/windows/win32/api/shellapi/ns-shellapi-shellexecuteinfow
---------------------------------------------------------------------------------------------------------------}
function ExecuteAsAdmin(CONST ExeFile: string; Params: string = ''; hWnd: HWND = 0; Wait: Boolean = FALSE): Boolean;
VAR
  ShellInfo: TShellExecuteInfo;
begin
  if not FileExists(ExeFile) then raise Exception.Create('ExecuteAsAdmin: file not found: ' + ExeFile);

  FillChar(ShellInfo, SizeOf(ShellInfo), 0);
  ShellInfo.cbSize:= SizeOf(ShellInfo);
  ShellInfo.fMask:= SEE_MASK_FLAG_DDEWAIT OR SEE_MASK_FLAG_NO_UI;
  ShellInfo.Wnd:= hWnd;
  ShellInfo.lpVerb:= 'runas';
  ShellInfo.lpFile:= PChar(ExeFile);
  ShellInfo.lpParameters:= PChar(Params);
  ShellInfo.nShow:= SW_SHOWNORMAL;
  if Wait
  then ShellInfo.fMask:= ShellInfo.fMask OR SEE_MASK_NOCLOSEPROCESS;

  Result:= ShellExecuteEx(@ShellInfo);
  if Result AND Wait AND (ShellInfo.hProcess <> 0) then
   begin
    WaitForSingleObject(ShellInfo.hProcess, INFINITE);
    CloseHandle(ShellInfo.hProcess);
   end;
end;


{---------------------------------------------------------------------------------------------------------------
   StartFile

   See: https://learn.microsoft.com/en-us/windows/win32/api/shellapi/nf-shellapi-shellexecuteexw
---------------------------------------------------------------------------------------------------------------}
function StartFile(CONST FileName, Params, StartFolder: string; Window: HWND; OUT ProcessId: Cardinal): string;
VAR
  Info: TShellExecuteInfo;
  Fault: Cardinal;
begin
  ProcessId:= 0;
  FillChar(Info, SizeOf(Info), 0);
  Info.cbSize:= SizeOf(Info);
  Info.fMask := SEE_MASK_FLAG_NO_UI OR SEE_MASK_NOCLOSEPROCESS;
  Info.Wnd   := Window;
  Info.lpFile:= PChar(FileName);
  if Params <> ''
  then Info.lpParameters:= PChar(Params);
  if StartFolder <> ''
  then Info.lpDirectory:= PChar(StartFolder);
  Info.nShow := SW_SHOWNORMAL;

  if ShellExecuteEx(@Info) then
   begin
    if Info.hProcess <> 0 then
     begin
      ProcessId:= GetProcessId(Info.hProcess);
      CloseHandle(Info.hProcess);
     end;
    EXIT('');
   end;

  Fault:= GetLastError;
  if Fault = ERROR_CANCELLED
  then EXIT('');
  Result:= Trim(SysErrorMessage(Fault));
  if Result = ''
  then Result:= 'Windows error ' + IntToStr(Fault);
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteFileAndWait

   Executes a program using ShellExecuteEx and waits for it to finish.

   Parameters:
     Hide     - If True, launches with SW_HIDE (for console apps)
     WaitTime - Maximum time to wait in milliseconds, or INFINITE

   Returns:
     FALSE only when ShellExecuteEx itself could not launch. A wait that times out, or fails, still returns TRUE.

   Note:
     Application.ProcessMessages runs during the wait, so the GUI stays alive.
     That also means this code can be re-entered: the user can start a second launch before the first one finishes.

   See:
     http://stackoverflow.com/questions/4295285/how-can-i-wait-for-a-command-line-program-to-finish
     https://blogs.msdn.microsoft.com/larryosterman/2004/06/02/things-you-shouldnt-do-part-4-msgwaitformultipleobjects-is-a-very-tricky-api/
---------------------------------------------------------------------------------------------------------------}
function ExecuteFileAndWait(CONST ExeFile: string; Params: string = '';
  Hide: Boolean = FALSE; WaitTime: Cardinal = INFINITE): Boolean;
VAR
  ShellInfo: TShellExecuteInfo;
begin
  if not FileExists(ExeFile) then raise Exception.Create('ExecuteFileAndWait: file not found: ' + ExeFile);

  FillChar(ShellInfo, SizeOf(ShellInfo), 0);
  ShellInfo.cbSize:= SizeOf(ShellInfo);
  ShellInfo.fMask:= SEE_MASK_NOCLOSEPROCESS or SEE_MASK_FLAG_DDEWAIT;
  ShellInfo.Wnd:= GetActiveWindow;
  ShellInfo.lpVerb:= 'open';
  ShellInfo.lpParameters:= PChar(Params);
  ShellInfo.lpFile:= PChar(ExeFile);

  if Hide
  then ShellInfo.nShow:= SW_HIDE
  else ShellInfo.nShow:= SW_SHOWNORMAL;

  if NOT ShellExecuteEx(@ShellInfo) then
    begin
      AppDataCore.LogError('ExecuteFileAndWait: '+ SysErrorMessage(GetLastError));
      EXIT(FALSE);
    end;

  { hProcess can be 0 even on success - "hProcess will be NULL if no process was launched", e.g. the
    document was handed to an already-running application (MSDN, SHELLEXECUTEINFO.hProcess). }
  if ShellInfo.hProcess <> 0 then
    begin
      WaitForProcess(ShellInfo.hProcess, WaitTime);
      CloseHandle(ShellInfo.hProcess);
    end;

  Result:= TRUE;
end;


{---------------------------------------------------------------------------------------------------------------
   UTILITY FUNCTIONS
---------------------------------------------------------------------------------------------------------------}


{---------------------------------------------------------------------------------------------------------------
   ExecuteURL

   Opens a link in the default program for it: the web browser, the mail program or the Claude desktop app.
   Details, and what is refused: OpenURL and IsAllowedURL in LightCore.Internet.pas.
---------------------------------------------------------------------------------------------------------------}
procedure ExecuteURL(URL: string);
begin
  LightCore.Internet.OpenURL(URL);
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteSendEmail

   Opens the default email client with a new message to the specified address.

   Parameters:
     EmailAddress - do NOT include the 'mailto:' prefix. This routine adds it.
---------------------------------------------------------------------------------------------------------------}
procedure ExecuteSendEmail(EmailAddress: string);
begin
  if EmailAddress = '' then EXIT;

  { ShellExecute with mailto: protocol opens default email client }
  ShellExecute(0, NIL, PChar('mailto:' + EmailAddress), NIL, NIL, SW_SHOW);
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteExplorer

   Opens Windows Explorer at the specified path.
   Uses 'explore' verb to open Explorer view (not just browse).
---------------------------------------------------------------------------------------------------------------}
procedure ExecuteExplorer(Path: string);
begin
  if Path = '' then EXIT;

  if DirectoryExists(Path)
  then ShellExecute(0, 'explore', PChar(Path), NIL, NIL, SW_SHOW)
  else
    AppDataCore.LogError('ExecuteExplorer: folder not found: '+ Path);
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteExplorerSelect

   Opens the folder of FileName in Windows Explorer, with the file selected.
   FileName is a full path with backslashes. The shell does not read a relative name, '/' or the \\?\ prefix.
   The calling thread needs COM. The main thread of a VCL program has it (TApplication.Create calls OleInitialize).

   Returns:
     A missing file, or a folder, RAISES. Returns FALSE when the shell cannot read the name or cannot open the window.

   See:
     https://learn.microsoft.com/en-us/windows/win32/api/shlobj_core/nf-shlobj_core-shparsedisplayname
     https://learn.microsoft.com/en-us/windows/win32/api/shlobj_core/nf-shlobj_core-shopenfolderandselectitems
     https://learn.microsoft.com/en-us/windows/win32/api/shlobj_core/nf-shlobj_core-ilfree
---------------------------------------------------------------------------------------------------------------}
function ExecuteExplorerSelect(FileName: string): Boolean;
VAR
  ShellItem: PItemIDList;     { How the shell names the file. Allocated by the shell, freed here }
  Unused: DWORD;
begin
  if NOT FileExists(FileName)
  then RAISE Exception.Create('ExecuteExplorerSelect: file not found: ' + FileName);

  ShellItem:= NIL;
  Unused:= 0;
  if Failed(SHParseDisplayName(PChar(FileName), NIL, ShellItem, 0, Unused)) then EXIT(FALSE);

  TRY
    { With a count of 0, the first parameter is the item to select, and its parent is the folder to open }
    Result:= SHOpenFolderAndSelectItems(ShellItem, 0, NIL, 0) = S_OK;
  FINALLY
    ILFree(ShellItem);
  END;
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteControlPanel_ScreenRes

   Opens Windows Control Panel to the Screen Resolution / Display Settings page.

   Uses CreateProcess to launch control.exe with the display settings applet.

   See:
     http://stackoverflow.com/questions/18919089/how-to-execute-items-in-control-panel
     http://msdn.microsoft.com/en-us/library/windows/desktop/cc144191
---------------------------------------------------------------------------------------------------------------}
procedure ExecuteControlPanel_ScreenRes;
VAR
  App: string;
begin
  App:= GetWinDir + 'system32\control.exe';
  if NOT FileExists(App) then
    begin
      AppDataCore.LogError('ExecuteControlPanel_ScreenRes: file not found: '+ App);
      EXIT;
    end;

  if NOT ExecuteProc(App + ' desk.cpl,Settings@Settings')
  then RaiseLastOSError;
end;


end.
