UNIT LightVcl.Common.ExecuteProc;

{=============================================================================================================
   Execute Process

   2026.12.25
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
==============================================================================================================

   Execute external processes using the CreateProcess API (recommended over ShellExecute).

   ShellExecute vs CreateProcess:
      CreateProcess - More complex but provides full control over process creation, handles,
                      environment, and I/O redirection. Required for capturing stdout/stderr.
      ShellExecute  - Simpler API but limited control. Cannot capture output.
                      Use ShellExecuteEx for more information about launched application.

   Functions:
      ExecuteProc         - Launch process without waiting (fire and forget)
      ExecuteProcMsg      - Launch process with error message on failure
      ExecuteAndWait      - Launch process and wait for completion with exit code
      WaitForProcess      - Wait for a process that is already running
      ExecuteAndGetOut    - Launch process and capture stdout (static, after completion)
      ExecuteAndGetOutDyn - Launch process and capture stdout dynamically (while running)

   Notes:
      - ExecuteProc cannot run programs requiring admin rights (UAC elevation)
      - For elevated execution, use ShellExecute with 'runas' verb
      - ExecuteProc and ExecuteProcMsg accept command line parameters inside the ExeFile string.
        ExecuteAndWait does not: it wraps ExeFile in quotes as one path, so its parameters go in the separate Params argument.

   For cross-platform see:
      Jedi.Execute - www.delphicorner.f9.co.uk/articles/wapi4.htm

   In this group:
     * LightVcl.Common.Shell.pas
     * LightVcl.Common.System.pas
     * LightVcl.Common.Window.pas
     * LightVcl.Common.WindowMetrics.pas
     * LightVcl.Common.ExecuteProc.pas
     * LightVcl.Common.ExecuteShell.pas
     * LightCore.Process.pas

   Tester:
      c:\Projects\Testers\Tester Execute program (ShellExecute, CreateProcess)\

=============================================================================================================}

INTERFACE
USES
    WinApi.Windows, System.SysUtils, Vcl.Forms;


{ Executes a process and shows error message if it fails }
function ExecuteProcMsg(ExeFile: string): Boolean;

{ Executes a process without waiting. Returns True if process was created.
  WindowState: SW_SHOWNORMAL, SW_HIDE, SW_MINIMIZE, etc. }
function ExecuteProc(ExeFile: string; WindowState: Integer = SW_SHOWNORMAL): Boolean;

{ Executes a process and waits for it to complete.
  Returns the process exit code.
  WaitTime: Maximum wait time in milliseconds, or INFINITE. When the time is over the process keeps running, and the result is STILL_ACTIVE (259).
  Hide: If True, hides console window (for console apps only). }
function ExecuteAndWait(ExeFile: string; Params: string = ''; Hide: Boolean = FALSE; WaitTime: Cardinal = INFINITE): Cardinal;

{ Waits until the process ends or WaitTime (milliseconds, or INFINITE) is over. Calls Application.ProcessMessages, so the GUI stays alive.
  hProcess must not be 0. }
procedure WaitForProcess(hProcess: THandle; WaitTime: Cardinal);

{ Executes a command and captures its stdout after completion.
  CmdLine: Command to execute (passed to cmd.exe /C)
  Work: Working directory for the process }
function ExecuteAndGetOut(CONST CmdLine: string; Work: string = 'C:\'): string;

{$IFDEF MSWINDOWS}
{ Executes a command and captures its stdout dynamically while running.
  Output: Callback procedure receiving output text chunks.
  AntiFreeze: If True, calls Application.ProcessMessages during wait (use with caution).
  Timeout: Poll interval in milliseconds. }
procedure ExecuteAndGetOutDyn(CONST CmdLine: string; CONST Output: TProc<string>;
  AntiFreeze: Boolean; Hide: Boolean = TRUE; Timeout: Cardinal = 100);
{$ENDIF}



IMPLEMENTATION

USES
   System.Math,
   LightCore, LightCore.SystemConsole, LightCore.TextFile, LightVcl.Common.Dialogs;


{---------------------------------------------------------------------------------------------------------------
   ExecuteProcMsg

   Executes a process using CreateProcess and shows an error message if it fails.
   Wrapper around ExecuteProc that provides user feedback on failure.

   Parameters:
     ExeFile - Full path to executable, may include command line arguments

   Returns:
     True if process was created successfully
---------------------------------------------------------------------------------------------------------------}
function ExecuteProcMsg(ExeFile: string): Boolean;
begin
  Result:= ExecuteProc(ExeFile);
  if NOT Result
  then MessageError('Cannot execute file' + CRLFw + ExeFile);
end;


{ Puts the program path of a command line in quotes: 'C:\My Tools\App.exe /x' -> '"C:\My Tools\App.exe" /x'.
  Without quotes, CreateProcess cuts a path at each space: for 'C:\Program Files\MyApp.exe' it runs 'C:\Program.exe' when that file exists.
  https://learn.microsoft.com/en-us/windows/win32/api/processthreadsapi/nf-processthreadsapi-createprocessw

  The program path ends at the first '.exe' that is followed by a space or by the end of the text; an existing file wins over an earlier '.exe'.
  The text stays as it is when it does not start with a full path ('cmd /c dir', a path already in quotes),
  or when the part before '.exe' cannot be one path, because that '.exe' belongs to a parameter ('C:\Windows\System32\cmd /c D:\App.exe'). }
function QuoteProgramPath(CONST CmdLine: string): string;
CONST
  Ext = '.exe';
VAR
  Lower: string;
  PathEnd, FirstEnd: Integer;
begin
  { The text is the path of an existing file, so it holds no parameters }
  if FileExists(CmdLine)
  then EXIT('"' + CmdLine + '"');

  if (Copy(CmdLine, 2, 2) <> ':\') AND (Copy(CmdLine, 1, 2) <> '\\')
  then EXIT(CmdLine);

  Lower   := LowerCase(CmdLine);
  FirstEnd:= 0;
  PathEnd := Pos(Ext, Lower);
  while PathEnd > 0 do
    begin
      Inc(PathEnd, Length(Ext) - 1);                                         { The last character of '.exe' }
      if LastDelimiter('"/:*?<>|', Copy(CmdLine, 1, PathEnd)) > 2            { 2 = the colon of the drive }
      then Break;

      if (PathEnd = Length(CmdLine)) OR (CmdLine[PathEnd + 1] = ' ') then
        begin
          if FirstEnd = 0
          then FirstEnd:= PathEnd;
          if FileExists(Copy(CmdLine, 1, PathEnd)) then
            begin
              FirstEnd:= PathEnd;
              Break;
            end;
        end;
      PathEnd:= Pos(Ext, Lower, PathEnd + 1);
    end;

  if FirstEnd = 0
  then Result:= CmdLine
  else Result:= '"' + Copy(CmdLine, 1, FirstEnd) + '"' + Copy(CmdLine, FirstEnd + 1, MaxInt);
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteProc

   Creates a new process using CreateProcess API.
   The function returns immediately after process creation (does not wait for completion).

   Accepts command line parameters in ExeFile. Example: 'C:\MyApp.exe /c /debug'
   A full path that ends in .exe gets its quotes here (see QuoteProgramPath), also when the file is missing.
   Any other program (.com, .bat, no extension) whose path contains spaces needs quotes when it has parameters: '"C:\My Tools\Start.bat" /debug'.
   Does NOT support: mailto: links, .lnk files, URLs, or document associations.
   For those use cases, use ShellExecute instead.

   WARNING: Cannot run programs requiring admin rights (UAC elevation).
   See: https://stackoverflow.com/questions/14130282/launch-an-exe-with-elevated-privileges

   Parameters:
     ExeFile     - Executable path with optional command line arguments
     WindowState - Window display state (SW_SHOWNORMAL, SW_HIDE, SW_MINIMIZE, etc.)

   Returns:
     True if process was created successfully
---------------------------------------------------------------------------------------------------------------}
function ExecuteProc(ExeFile: string; WindowState: Integer = SW_SHOWNORMAL): Boolean;
VAR
  SI: TStartupInfo;
  PI: TProcessInformation;
begin
  if ExeFile = ''
  then raise Exception.Create('ExecuteProc: ExeFile parameter cannot be empty');

  ExeFile:= QuoteProgramPath(ExeFile);

  { UniqueString ensures ExeFile has unique reference - required because CreateProcess may modify the command line buffer }
  UniqueString(ExeFile);

  ZeroMemory(@SI, SizeOf(SI));
  SI.cb:= SizeOf(SI);
  SI.dwFlags:= STARTF_USESHOWWINDOW;
  SI.wShowWindow:= WindowState;

  Result:= CreateProcess(NIL, PChar(ExeFile), NIL, NIL, FALSE, CREATE_NEW_CONSOLE or NORMAL_PRIORITY_CLASS, NIL, NIL, SI, PI);

  if Result then
    begin
      { Close handles immediately - we don't need to wait or interact with the process }
      CloseHandle(PI.hThread);
      CloseHandle(PI.hProcess);
    end;
end;


{ Each message ends the call to MsgWaitForMultipleObjects, so the next call gets only the time that is left. With the full WaitTime in each call, a program with a running TTimer would never time out.
  Do NOT turn the loop into 'UNTIL WaitRes = WAIT_OBJECT_0': on WAIT_FAILED (a bad handle) it would spin at 100% CPU, and WAIT_TIMEOUT would never end it. }
procedure WaitForProcess(hProcess: THandle; WaitTime: Cardinal);
VAR
  StartTime: UInt64;
  WaitRes, Remaining: DWORD;
begin
  StartTime:= GetTickCount64;
  Remaining:= WaitTime;
  REPEAT
    Application.ProcessMessages;
    if WaitTime <> INFINITE
    then Remaining:= Max(0, Int64(WaitTime) - Int64(GetTickCount64 - StartTime));   { 0 = one last look at the process, without waiting }
    WaitRes:= MsgWaitForMultipleObjects(1, hProcess, FALSE, Remaining, QS_ALLINPUT);
  UNTIL (WaitRes <> WAIT_OBJECT_0 + 1) OR (Remaining = 0);
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteAndWait

   Executes a program and waits for it to finish.
   Keeps UI responsive by processing messages during the wait.

   Parameters:
     ExeFile  - Full path to executable
     Params   - Command line parameters (separate from ExeFile)
     Hide     - If True, hides console window. Only affects console applications;
                most GUI applications ignore this flag.
     WaitTime - Maximum time to wait in milliseconds, or INFINITE

   Returns:
     Process exit code.
     STILL_ACTIVE (259) when WaitTime is over before the process ends. The process is not stopped.

   Raises:
     EOSError if CreateProcess fails

   Note:
     Uses Application.ProcessMessages to keep UI responsive during wait.
     This is intentional for UI responsiveness but be aware of reentrancy issues.

   See:
     https://github.com/jrsoftware/issrc/blob/master/Projects/SetupLdr.dpr
     https://stackoverflow.com/questions/26775794/hide-process-window-with-createprocess
---------------------------------------------------------------------------------------------------------------}
function ExecuteAndWait(ExeFile: string; Params: string = ''; Hide: Boolean = FALSE; WaitTime: Cardinal = INFINITE): Cardinal;
VAR
  CmdLine: string;
  ExitCode: Cardinal;
  dwCreationFlags: Cardinal;
  StartupInfo: TStartupInfo;
  ProcessInfo: TProcessInformation;
begin
  if ExeFile = ''
  then raise Exception.Create('ExecuteAndWait: ExeFile parameter cannot be empty');

  CmdLine:= '"' + ExeFile + '" ' + Params;

  FillChar(StartupInfo, SizeOf(StartupInfo), 0);
  FillChar(ProcessInfo, SizeOf(ProcessInfo), 0);

  StartupInfo.cb:= SizeOf(StartupInfo);
  if Hide then
    begin
      StartupInfo.wShowWindow:= SW_HIDE;
      StartupInfo.dwFlags:= STARTF_USESHOWWINDOW;
      dwCreationFlags:= CREATE_NO_WINDOW;
    end
  else
    dwCreationFlags:= 0;

  if NOT CreateProcess(NIL, PChar(CmdLine), NIL, NIL, FALSE, dwCreationFlags, NIL, NIL, StartupInfo, ProcessInfo)
  then RaiseLastOSError;

  CloseHandle(ProcessInfo.hThread);

  WaitForProcess(ProcessInfo.hProcess, WaitTime);

  { Process any remaining messages after process exits.
    Important: there may be asynchronously-sent messages still queued if MWFMO saw the process terminate before checking for messages. }
  Application.ProcessMessages;
  ExitCode:= 0;   { Defined result if GetExitCodeProcess fails - otherwise stack garbage would be returned }
  GetExitCodeProcess(ProcessInfo.hProcess, ExitCode);

  CloseHandle(ProcessInfo.hProcess);
  Result:= ExitCode;
end;


{---------------------------------------------------------------------------------------------------------------
   ExecuteAndGetOut

   Executes a DOS/console command and captures its complete stdout output.
   Waits for the command to complete before returning.

   The command is executed via 'cmd.exe /C' which closes the console after completion.

   Parameters:
     CmdLine - Command to execute (will be passed to cmd.exe /C)
     Work    - Working directory for the command

   Returns:
     Complete stdout output as a string

   Example:
     Output := ExecuteAndGetOut('dir /b');
     Output := ExecuteAndGetOut('ping localhost', 'C:\Windows');

   Note:
     Output is captured in chunks using a fixed buffer. Large outputs are handled
     correctly through the read loop.
     The bytes are converted after the last chunk, because the end of a chunk can cut a character in two.
     The text may be UTF-16 or OEM: see ConsoleOutputToStr in LightCore.SystemConsole.pas.

   See:
     http://stackoverflow.com/questions/9119999/getting-output-from-a-shell-dos-app-into-a-delphi-app
---------------------------------------------------------------------------------------------------------------}
{$WARN SYMBOL_PLATFORM OFF}    { Win32Check is marked 'platform' (System.SysUtils). This whole unit is Windows-only, so W1002 carries no information here - same suppression ExecuteAndGetOutDyn already uses. }
function ExecuteAndGetOut(CONST CmdLine: string; Work: string = 'C:\'): string;
VAR
  SecAtrrs: TSecurityAttributes;
  StartupInfo: TStartupInfo;
  ProcessInfo: TProcessInformation;
  StdOutPipeRead, StdOutPipeWrite: THandle;
  WasOK: Boolean;
  Buffer: array[0..4095] of Byte;
  Bytes: TBytes;
  OldLen: Integer;
  BytesRead: Cardinal;
  ProcessCreated: Boolean;
  LastErr: DWORD;
begin
  if CmdLine = ''
  then raise Exception.Create('ExecuteAndGetOut: CmdLine parameter cannot be empty');

  Result:= '';

  { Setup security attributes to allow handle inheritance }
  SecAtrrs.nLength:= SizeOf(SecAtrrs);
  SecAtrrs.bInheritHandle:= True;
  SecAtrrs.lpSecurityDescriptor:= NIL;

  { Create pipe for stdout redirection }
  Win32Check(CreatePipe(StdOutPipeRead, StdOutPipeWrite, @SecAtrrs, 0));
  TRY
    { Configure startup info for hidden window with redirected output }
    FillChar(StartupInfo, SizeOf(StartupInfo), 0);
    StartupInfo.cb:= SizeOf(StartupInfo);
    StartupInfo.dwFlags:= STARTF_USESHOWWINDOW or STARTF_USESTDHANDLES;
    StartupInfo.wShowWindow:= SW_HIDE;
    StartupInfo.hStdInput:= GetStdHandle(STD_INPUT_HANDLE);  { Don't redirect stdin }
    StartupInfo.hStdOutput:= StdOutPipeWrite;
    StartupInfo.hStdError:= StdOutPipeWrite;

    { Create the process. /C flag closes cmd.exe when command completes }
    ProcessCreated:= CreateProcess(NIL, PChar('cmd.exe /C ' + CmdLine), NIL, NIL, TRUE, 0, NIL, PChar(Work), StartupInfo, ProcessInfo);
    LastErr:= GetLastError;   { Capture now - the CloseHandle below may overwrite it }

    { Close write end of pipe - child process has its own handle now.
      We must close our handle so ReadFile will see EOF when child exits. }
    CloseHandle(StdOutPipeWrite);

    { Raise instead of silently returning '' - a failure (e.g. invalid Work folder) must not be indistinguishable from empty output }
    if NOT ProcessCreated
    then RaiseLastOSError(Integer(LastErr));

    TRY
      { Read all output from the pipe }
      REPEAT
        WasOK:= WinApi.Windows.ReadFile(StdOutPipeRead, Buffer, SizeOf(Buffer), BytesRead, NIL);
        if BytesRead > 0 then
          begin
            OldLen:= Length(Bytes);
            SetLength(Bytes, OldLen + Integer(BytesRead));
            Move(Buffer[0], Bytes[OldLen], BytesRead);
          end;
      UNTIL NOT WasOK or (BytesRead = 0);
      WaitForSingleObject(ProcessInfo.hProcess, INFINITE);
      Result:= ConsoleOutputToStr(Bytes);
    FINALLY
      CloseHandle(ProcessInfo.hThread);
      CloseHandle(ProcessInfo.hProcess);
    END;
  FINALLY
    CloseHandle(StdOutPipeRead);
  END;
end;
{$WARN SYMBOL_PLATFORM ON}


{---------------------------------------------------------------------------------------------------------------
   ExecuteAndGetOutDyn

   Executes a DOS/console command and captures its stdout dynamically while running.
   Unlike ExecuteAndGetOut, this function provides output in real-time through a callback.

   Parameters:
     CmdLine    - Command to execute
     Output     - Callback procedure receiving output text as it becomes available.
                  May be called multiple times with chunks of output.
                  The text must be in the OEM code page.
     AntiFreeze - If True, calls Application.ProcessMessages during wait loops.
                  WARNING: Use with caution as this can cause reentrancy issues.
     Hide       - If True, hides console window
     Timeout    - Poll interval in milliseconds (how often to check for output)

   Example:
     ExecuteAndGetOutDyn('ping localhost',
       procedure(Text: string)
       begin
         Memo1.Lines.Add(Text);
       end,
       True, True, 100);

   Note:
     Application.ProcessMessages is used when AntiFreeze=True to keep UI responsive.
     Be aware this can cause reentrancy if callback triggers operations.

   See:
     http://stackoverflow.com/questions/25723807/execute-dos-program-and-get-output-dynamically
     https://gist.github.com/mmmunk/cbe059f06c42f60724ccdcf58f60a2b9
---------------------------------------------------------------------------------------------------------------}
{$IFDEF MSWINDOWS}
{$WARN SYMBOL_PLATFORM OFF}
procedure ExecuteAndGetOutDyn(CONST CmdLine: string; CONST Output: TProc<string>;
  AntiFreeze: Boolean; Hide: Boolean = TRUE; Timeout: Cardinal = 100);
CONST
  InheritHandleSecurityAttributes: TSecurityAttributes = (nLength: SizeOf(TSecurityAttributes); bInheritHandle: True);
VAR
  FileSize: Int64;
  SI: TStartupInfo;
  PI: TProcessInformation;
  WaitRes, BytesRead: DWORD;
  ProcCreationFlags: Cardinal;
  hReadStdout, hWriteStdout: THandle;
  WritableCmd: string;
  Bytes: TBytes;
begin
  if CmdLine = ''
  then raise Exception.Create('ExecuteAndGetOutDyn: CmdLine parameter cannot be empty');

  { CreateProcessW WRITES into lpCommandLine - it inserts a null to split the module name from the arguments - so that pointer must never address read-only memory.
    Microsoft: "this parameter cannot be a pointer to read-only memory (such as a const variable or a literal string). If this parameter is a constant string, the function may cause an access violation."
    https://learn.microsoft.com/en-us/windows/win32/api/processthreadsapi/nf-processthreadsapi-createprocessw
    CmdLine is a CONST parameter, so a caller passing a literal gives us a pointer into the EXE's read-only data and PChar() hands that straight to the API.
    UniqueString forces a heap copy with a refcount of 1. }
  WritableCmd:= CmdLine;
  UniqueString(WritableCmd);

  Win32Check(CreatePipe(hReadStdout, hWriteStdout, @InheritHandleSecurityAttributes, 0));
  TRY
    SI:= Default(TStartupInfo);
    SI.cb:= SizeOf(TStartupInfo);
    SI.dwFlags:= STARTF_USESTDHANDLES;
    SI.hStdOutput:= hWriteStdout;
    SI.hStdError:= hWriteStdout;

    if Hide
    then ProcCreationFlags:= CREATE_NO_WINDOW + NORMAL_PRIORITY_CLASS
    else ProcCreationFlags:= CREATE_NEW_PROCESS_GROUP + NORMAL_PRIORITY_CLASS;

    Win32Check(CreateProcess(NIL, PChar(WritableCmd), NIL, NIL, True, ProcCreationFlags, NIL, NIL, SI, PI));

    TRY
      WHILE True DO
        begin
          WaitRes:= WaitForSingleObject(PI.hProcess, Timeout);
          Win32Check(WaitRes <> WAIT_FAILED);

          { Read all available output }
          WHILE True DO
            begin
              { Keep UI responsive if requested (use with caution) }
              if AntiFreeze then Application.ProcessMessages;

              Win32Check(GetFileSizeEx(hReadStdout, FileSize));
              if FileSize = 0 then Break;

              SetLength(Bytes, 1024);
              Win32Check(WinApi.Windows.ReadFile(hReadStdout, Bytes[0], Length(Bytes), BytesRead, NIL));
              if BytesRead = 0 then Break;

              SetLength(Bytes, BytesRead);
              if Assigned(Output) then Output(OemToStr(Bytes));
            end;

          if WaitRes = WAIT_OBJECT_0 then Break;
        end;
    FINALLY
      CloseHandle(PI.hProcess);
      CloseHandle(PI.hThread);
    END;
  FINALLY
    CloseHandle(hReadStdout);
    CloseHandle(hWriteStdout);
  END;
end;
{$WARN SYMBOL_PLATFORM ON}
{$ENDIF}


end.
