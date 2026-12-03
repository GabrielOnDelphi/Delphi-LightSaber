UNIT LightCore.Process;

{=============================================================================================================
   Process Management

   2026.09.11
   www.GabrielMoraru.com

==============================================================================================================

  System functions to query and control running processes:
     * ProcessRunning - Check if a process with given name is running
     * KillProcess    - Terminate all processes matching a given name, or only the process of a given EXE path

  Both routines exist only on Windows. Off Windows the unit declares nothing, so a call made in an Android, macOS or iOS build fails to compile instead of returning a wrong Boolean.

  Note:
     Process.szExeFile from TProcessEntry32 only contains the filename without path,
     so ProcessRunning cannot distinguish between processes with the same name running from different locations.
     KillProcess, given a path, reads the EXE path of each process of that name with QueryFullProcessImageName.

  Also see: https://www.experts-exchange.com/questions/20290838/Killing-Exes-running-from-a-delphi-application.html

  In this group:
     * LightVcl.Common.Shell.pas
     * LightVcl.Common.System.pas
     * LightVcl.Common.Window.pas
     * LightVcl.Common.WindowMetrics.pas
     * LightVcl.Common.ExecuteProc.pas
     * LightVcl.Common.ExecuteShell.pas
     * LightCore.Process.pas

  Also see:
     https://github.com/HemulGM/TProcessDelphi - TProcess allows one to capture the output from an executable in a cross platform way without using low level API calls and pipes (this is a wrapper around them).

=============================================================================================================}

INTERFACE
{$IFDEF MSWINDOWS}
USES
   Winapi.Windows,
   System.SysUtils, Winapi.TlHelp32;


 function ProcessRunning   (CONST ExeFileName: string): Boolean;
 function KillProcess      (CONST ExeName: string): Boolean;
{$ENDIF}

{ Historical note: GetProcessExeFromHandle and GetProcessExeFromName were considered
  but abandoned due to issues. See: https://stackoverflow.com/questions/42637165
  The implementations below reference TProcessInfo which is not available. }

IMPLEMENTATION
{$IFDEF MSWINDOWS}




{ Returns True if the specified process is found running.

  Parameters:
    ExeFileName - Process name to search for. Can be just the filename (e.g., "notepad.exe")
                  or a full path (e.g., "C:\Windows\notepad.exe"). Only the filename part is used.

  Limitation:
    Process.szExeFile only contains the filename without path. If multiple processes with the
    same name run from different locations, we cannot distinguish between them. }
function ProcessRunning(CONST ExeFileName: string): Boolean;
VAR
  SnapshotHandle: THandle;
  Process: TProcessEntry32;
  TargetExeName: string;
begin
  if ExeFileName = ''
  then raise Exception.Create('ProcessRunning: ExeFileName parameter cannot be empty');

  Result:= FALSE;
  { Extract just the filename - szExeFile never contains path information }
  TargetExeName:= ExtractFileName(ExeFileName);
  Process.dwSize:= SizeOf(Process);

  SnapshotHandle:= CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
  if SnapshotHandle = INVALID_HANDLE_VALUE then EXIT;

  TRY
    if Process32First(SnapshotHandle, Process) then
      REPEAT
        if SameText(Process.szExeFile, TargetExeName)
        then EXIT(TRUE);
      UNTIL NOT Process32Next(SnapshotHandle, Process);
  FINALLY
    CloseHandle(SnapshotHandle);
  END;
end;


CONST
  { Access right needed by QueryFullProcessImageName (https://learn.microsoft.com/en-us/windows/win32/procthread/process-security-and-access-rights). Winapi.Windows does not declare it. }
  PROCESS_QUERY_LIMITED_INFORMATION = $1000;

{ Declared here because Winapi.Windows does not import it. Signature: https://learn.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-queryfullprocessimagenamew }
function QueryFullProcessImageNameW(hProcess: THandle; dwFlags: DWORD; lpExeName: PWideChar; VAR lpdwSize: DWORD): BOOL; stdcall; external kernel32 name 'QueryFullProcessImageNameW';


{ Returns the full path of the EXE of a process, or '' when it cannot be read (no access, or the process has ended) }
function processImagePath(ProcessID: DWORD): string;
VAR
  ProcessHandle: THandle;
  Size: DWORD;
begin
  Result:= '';
  ProcessHandle:= OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, ProcessID);
  if ProcessHandle = 0 then EXIT;
  TRY
    SetLength(Result, 32767);                                             { The longest path Windows allows }
    Size:= Length(Result);
    if QueryFullProcessImageNameW(ProcessHandle, 0, PWideChar(Result), Size)   { 0 = Win32 path format }
    then SetLength(Result, Size)
    else Result:= '';
  FINALLY
    CloseHandle(ProcessHandle);
  END;
end;


{ Terminates the running processes that match ExeName.

  Parameters:
    ExeName - A file name (e.g., "notepad.exe"): every process of that name is killed, from any folder.
              A path (e.g., "C:\Tools\notepad.exe"): only a process whose EXE is that exact file is killed (case-insensitive).
              A process whose EXE path cannot be read (access denied) is then left alone.

  Returns:
    TRUE  - All matching processes were terminated, or no matching processes found.
    FALSE - At least one matching process could not be terminated (insufficient rights,
            protected process, etc.), or process enumeration failed.

  Note:
    Requires PROCESS_TERMINATE right; may fail for elevated/system processes. }
function KillProcess(CONST ExeName: string): Boolean;
VAR
  SnapshotHandle: THandle;
  ProcEntry: TProcessEntry32;
  ProcessHandle: THandle;
  TargetExeName, TargetPath: string;
begin
  if ExeName = ''
  then raise Exception.Create('KillProcess: ExeName parameter cannot be empty');

  Result:= TRUE;
  { szExeFile holds the file name only, so the snapshot is searched by name. A path is then checked against the EXE path of each process of that name. }
  TargetExeName:= ExtractFileName(ExeName);
  if ExtractFilePath(ExeName) <> ''
  then TargetPath:= ExpandFileName(ExeName)
  else TargetPath:= '';

  SnapshotHandle:= CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
  if SnapshotHandle = INVALID_HANDLE_VALUE
  then EXIT(FALSE);

  TRY
    ProcEntry.dwSize:= SizeOf(ProcEntry);
    if Process32First(SnapshotHandle, ProcEntry)
    then
        REPEAT
          { szExeFile only contains filename, but use ExtractFileName for safety }
          if SameText(ExtractFileName(ProcEntry.szExeFile), TargetExeName)
          AND ((TargetPath = '') OR SameText(processImagePath(ProcEntry.th32ProcessID), TargetPath)) then
          begin
            ProcessHandle:= OpenProcess(PROCESS_TERMINATE, False, ProcEntry.th32ProcessID);
            if ProcessHandle <> 0
            then
              begin
                TRY
                  { Exit code 0 signals normal termination }
                  if NOT TerminateProcess(ProcessHandle, 0)
                  then Result:= FALSE;
                  { Continue trying to kill other matching processes even if one fails }
                FINALLY
                  CloseHandle(ProcessHandle);
                END;
              end
            else
              Result:= FALSE; { OpenProcess failed - likely insufficient rights }
          end;
        UNTIL NOT Process32Next(SnapshotHandle, ProcEntry)
    else
      { Process32First failed - cannot enumerate processes }
      Result:= FALSE;
  FINALLY
    CloseHandle(SnapshotHandle);
  END;
end;
{$ENDIF}


{-------------------------------------------------------------------------------------------------------------
   ARCHIVED CODE - Not functional (references undefined types TProcessInfo/TProcessItem)
   Kept for historical reference only.
-------------------------------------------------------------------------------------------------------------
function GetProcessExeFromHandle(hWnd: HWND): string;
var
  ProcID: DWORD;
  ProcessInfo: TProcessInfo;
  ProcessItem: TProcessItem;
begin
  Result:= '';
  GetWindowThreadProcessId(hWnd, @ProcID);
  ProcessInfo:= TProcessInfo.Create(nil);
  try
    ProcessItem:= ProcessInfo.RunningProcesses.FindByID(ProcID);
    if Assigned(ProcessItem)
    then Result:= ProcessItem.ExeFile;
  finally
    FreeAndNil(ProcessInfo);
  end;
end;


function GetProcessExeFromName(Caption: string): string;
begin
  Result:= GetProcessExeFileFromHandle(FindWindow(NIL, Caption));
end;
-------------------------------------------------------------------------------------------------------------}




end.

