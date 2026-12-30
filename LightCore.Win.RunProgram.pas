UNIT LightCore.Win.RunProgram;

{$IFNDEF MSWINDOWS}
  {$MESSAGE FATAL 'LightCore.Win.RunProgram is Windows-only. Its package LightCore.Win builds for Win32 and Win64 only.'}
{$ENDIF}

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Starts another program, with or without waiting for it. No VCL, no FMX, no window of our own.

   RunAndCapture - runs a console program hidden and returns what it printed. It waits, so call it in a thread when the program can be slow.
     - The program gets no window (CREATE_NO_WINDOW), and an input that is empty from the start (NUL).
     - It runs in a Windows job object, so that a timeout, a cancel or the end of our own program (also a kill) ends it together with every process it started:
       a .cmd file often only starts the real program.
     - After a normal end, a process that the program started goes on.
     - It never raises because of the program: TRunResult says what happened.

   StartCmdLine  - starts a command line and does not wait.

   The parameter Environment of both, the variables that the new program gets:
     ''               = the variables of this process, as usual.
     a block of text  = these variables only: NAME=VALUE entries, each closed by #0, the block closed by one more #0.
                        EnvironmentBlock and FreshEnvironmentBlock (LightCore.Win.EnvironmentVar.pas) give such a block.
     It has no default value on purpose: a program can behave in another way because of a variable that it inherits.

   See also:
     LightVcl.Common.ExecuteProc.pas  - the same subject for a VCL program: waits with Application.ProcessMessages, runs a command through cmd.exe
     LightVcl.Common.ExecuteShell.pas - opens a document or a link through the Windows shell
     LightCore.Process.pas            - finds and ends running programs

   Windows-only unit, package LightCore.Win: job objects, CREATE_NO_WINDOW and the environment block exist on no other platform. A build for Android, macOS or iOS stops at the top of this unit with a fatal compiler message.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils;

CONST
  WINDOW_AS_USUAL = -1;     { StartCmdLine: the new program decides how its window looks }

TYPE
  TRunResult = record
    Started   : Boolean;    { FALSE: the program could not be started, Error says why }
    TimedOut  : Boolean;    { TRUE: it ran longer than the timeout and was ended }
    Cancelled : Boolean;    { TRUE: the function Cancelled ended it }
    ExitCode  : Cardinal;   { 1 when it was ended }
    Output    : string;     { What it wrote to the output and the error output, read as UTF-8. For a program that writes in the OEM code page: ConsoleOutputToStr(Bytes) of LightCore.SystemConsole }
    Bytes     : TBytes;     { The same, as it was written }
    Error     : string;
    DurationMs: Int64;
  end;

{ Runs ExePath with Args, hidden, and returns what it printed. Waits at most TimeoutMs.
  ExePath   : a file that exists. A name without a folder is looked for in the current folder only, never in PATH: see FindProgramOnPath (LightCore.Win.EnvironmentVar.pas).
  WorkFolder: the current folder of the program; '' = the folder of its EXE.
  Cancelled : asked every 20 ms while the program runs, on the calling thread; TRUE ends the program. May be NIL. An exception in it ends the program too, and reaches the caller. }
function RunAndCapture(CONST ExePath, Args, Environment: string; TimeoutMs: Cardinal; CONST WorkFolder: string= ''; CONST Cancelled: TFunc<Boolean>= NIL): TRunResult;

{ Starts a command line and does not wait. FALSE when Windows cannot start it.
  CmdLine    : a program name with a space must stand in quotes. Windows searches a name without a folder, also in PATH.
  WorkFolder : '' = the current folder of this process.
  Flags      : the creation flags of CreateProcess, for example CREATE_NO_WINDOW or CREATE_NEW_CONSOLE.
  WindowState: SW_HIDE, SW_SHOWNORMAL... or WINDOW_AS_USUAL }
function StartCmdLine(CONST CmdLine, WorkFolder, Environment: string; Flags: Cardinal= 0; WindowState: Integer= WINDOW_AS_USUAL): Boolean;


IMPLEMENTATION

USES
  Winapi.Windows, System.Classes, System.Diagnostics, LightCore.TextFile;

CONST
  WAIT_STEP_MS = 20;
  KILL_WAIT_MS = 2000;
  MAX_ROUND    = 1024 * 1024;    { Bytes read between two looks at the clock }


{ The environment as CreateProcess wants it: NIL = inherit }
function environmentPtr(CONST Environment: string): Pointer;
begin
  if Environment = ''
  then Result:= NIL
  else Result:= PChar(Environment);
end;


function RunAndCapture(CONST ExePath, Args, Environment: string; TimeoutMs: Cardinal; CONST WorkFolder: string= ''; CONST Cancelled: TFunc<Boolean>= NIL): TRunResult;
VAR
  Security: TSecurityAttributes;
  ReadPipe, WritePipe, NoInput, Job: THandle;
  Startup: TStartupInfo;
  ProcInfo: TProcessInformation;
  FullPath, CmdLine, Folder: string;
  BadBytes: Boolean;
  Output: TBytesStream;
  Buffer: array[0..4095] of Byte;
  Available, Got: DWORD;
  Watch: TStopwatch;
  Exited: Boolean;

  { Not more than MAX_ROUND: a program that writes without a pause must not keep us from the timeout }
  procedure drainPipe;
  VAR Rest: Integer;
  begin
    Rest:= MAX_ROUND;
    while (Rest > 0) AND PeekNamedPipe(ReadPipe, NIL, 0, NIL, @Available, NIL) AND (Available > 0) do
     begin
      if NOT ReadFile(ReadPipe, Buffer[0], SizeOf(Buffer), Got, NIL) OR (Got = 0) then Break;
      Output.WriteBuffer(Buffer[0], Got);
      Dec(Rest, Got);
     end;
  end;

  { TRUE: Windows ends the job when its last handle is closed, which it does itself when our program is killed
    (https://learn.microsoft.com/en-us/windows/win32/api/winnt/ns-winnt-jobobject_basic_limit_information) }
  procedure endJobWithUs(Enabled: Boolean);
  VAR Limits: TJobObjectExtendedLimitInformation;
  begin
    if Job = 0 then EXIT;
    Limits:= Default(TJobObjectExtendedLimitInformation);
    if Enabled
    then Limits.BasicLimitInformation.LimitFlags:= JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE;
    SetInformationJobObject(Job, JobObjectExtendedLimitInformation, @Limits, SizeOf(Limits));    { A failure leaves the job as it was before: only a kill of our program is not covered }
  end;

  procedure killChild;
  begin
    if (Job = 0) OR NOT TerminateJobObject(Job, 1)
    then TerminateProcess(ProcInfo.hProcess, 1);
    WaitForSingleObject(ProcInfo.hProcess, KILL_WAIT_MS);
  end;

begin
  Result:= Default(TRunResult);
  Watch:= TStopwatch.StartNew;

  if NOT FileExists(ExePath) then
   begin
    Result.Error:= 'file not found: ' + ExePath;
    EXIT;
   end;

  { FileExists looks for a name without a folder in the current folder, but CreateProcessW looks in the folder of our own EXE first
    (https://learn.microsoft.com/en-us/windows/win32/api/processthreadsapi/nf-processthreadsapi-createprocessw, lpCommandLine).
    With the full path Windows starts the file that was checked, and the folder given to the child is never empty (an empty one fails with error 123). }
  FullPath:= ExpandFileName(ExePath);

  Security:= Default(TSecurityAttributes);
  Security.nLength:= SizeOf(Security);
  Security.bInheritHandle:= TRUE;
  if NOT CreatePipe(ReadPipe, WritePipe, @Security, 0) then
   begin
    Result.Error:= 'CreatePipe failed: ' + SysErrorMessage(GetLastError);
    EXIT;
   end;

  { A program that reads its input gets "end of file" at once, instead of waiting for it }
  NoInput:= CreateFile('NUL', GENERIC_READ, FILE_SHARE_READ OR FILE_SHARE_WRITE, @Security, OPEN_EXISTING, 0, 0);
  if NoInput = INVALID_HANDLE_VALUE
  then NoInput:= 0;
  Job:= CreateJobObject(NIL, NIL);     { 0 = failed: then only the child itself can be ended }
  endJobWithUs(TRUE);

  Output:= TBytesStream.Create;
  TRY
    TRY
      SetHandleInformation(ReadPipe, HANDLE_FLAG_INHERIT, 0);   { Only the write end goes to the child }

      Startup:= Default(TStartupInfo);
      Startup.cb:= SizeOf(Startup);
      Startup.dwFlags:= STARTF_USESTDHANDLES OR STARTF_USESHOWWINDOW;
      Startup.wShowWindow:= SW_HIDE;
      Startup.hStdOutput:= WritePipe;
      Startup.hStdError := WritePipe;
      Startup.hStdInput := NoInput;

      CmdLine:= '"' + FullPath + '"';
      if Args <> '' then CmdLine:= CmdLine + ' ' + Args;
      UniqueString(CmdLine);   { CreateProcessW may write into the command line buffer }

      Folder:= ExcludeTrailingPathDelimiter(WorkFolder);
      if Folder = ''
      then Folder:= ExtractFileDir(FullPath)
      else
        if Folder[Length(Folder)] = ':'
        then Folder:= Folder + '\';      { "C:" means the current folder of that drive, not its root }

      { Suspended: the child must be in the job before it can start a process of its own }
      ProcInfo:= Default(TProcessInformation);
      if NOT CreateProcess(NIL, PChar(CmdLine), NIL, NIL, TRUE, CREATE_NO_WINDOW OR CREATE_UNICODE_ENVIRONMENT OR CREATE_SUSPENDED,
                           environmentPtr(Environment), PChar(Folder), Startup, ProcInfo) then
       begin
        Result.Error:= 'CreateProcess failed: ' + SysErrorMessage(GetLastError);
        EXIT;
       end;

      Result.Started:= TRUE;
      if (Job <> 0) AND NOT AssignProcessToJobObject(Job, ProcInfo.hProcess) then
       begin
        CloseHandle(Job);
        Job:= 0;
       end;
      ResumeThread(ProcInfo.hThread);
      CloseHandle(WritePipe);   { The child holds its own copy }
      WritePipe:= 0;
      TRY
        REPEAT
          Exited:= WaitForSingleObject(ProcInfo.hProcess, WAIT_STEP_MS) = WAIT_OBJECT_0;
          drainPipe;
          if NOT Exited AND (Watch.ElapsedMilliseconds > Int64(TimeoutMs)) then
           begin
            killChild;
            Result.TimedOut:= TRUE;
            Result.Error:= 'timed out after ' + IntToStr(TimeoutMs) + ' ms';
            Break;
           end;
          if NOT Exited AND Assigned(Cancelled) AND Cancelled() then
           begin
            killChild;
            Result.Cancelled:= TRUE;
            Result.Error:= 'cancelled';
            Break;
           end;
        UNTIL Exited;
        if Exited
        then endJobWithUs(FALSE);

        drainPipe;
        if NOT GetExitCodeProcess(ProcInfo.hProcess, Result.ExitCode)
        then Result.ExitCode:= $FFFFFFFF;
      FINALLY
        CloseHandle(ProcInfo.hThread);
        CloseHandle(ProcInfo.hProcess);
      END;

      Result.Bytes := Copy(Output.Bytes, 0, Output.Size);
      Result.Output:= BytesToText(Result.Bytes, BadBytes);
    FINALLY
      CloseHandle(ReadPipe);
      if WritePipe <> 0 then CloseHandle(WritePipe);
      if NoInput <> 0   then CloseHandle(NoInput);
      if Job <> 0       then CloseHandle(Job);
    END;
  FINALLY
    FreeAndNil(Output);
    Result.DurationMs:= Watch.ElapsedMilliseconds;
  END;
end;


function StartCmdLine(CONST CmdLine, WorkFolder, Environment: string; Flags: Cardinal= 0; WindowState: Integer= WINDOW_AS_USUAL): Boolean;
VAR
  Startup: TStartupInfo;
  ProcInfo: TProcessInformation;
  Buffer: string;
  FolderPtr: PChar;
begin
  Buffer:= CmdLine;
  UniqueString(Buffer);          { CreateProcessW may write into the command line buffer }

  Startup:= Default(TStartupInfo);
  Startup.cb:= SizeOf(Startup);
  if WindowState <> WINDOW_AS_USUAL then
   begin
    Startup.dwFlags:= STARTF_USESHOWWINDOW;
    Startup.wShowWindow:= WindowState;
   end;

  if WorkFolder = ''
  then FolderPtr:= NIL           { An empty text fails with error 123 }
  else FolderPtr:= PChar(WorkFolder);

  { Without CREATE_UNICODE_ENVIRONMENT Windows would read the block as ANSI }
  Result:= CreateProcess(NIL, PChar(Buffer), NIL, NIL, FALSE, Flags OR CREATE_UNICODE_ENVIRONMENT, environmentPtr(Environment), FolderPtr, Startup, ProcInfo);
  if Result then
   begin
    CloseHandle(ProcInfo.hThread);
    CloseHandle(ProcInfo.hProcess);
   end;
end;


end.
