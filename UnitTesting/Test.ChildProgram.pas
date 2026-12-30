UNIT Test.ChildProgram;

{=============================================================================================================
   Helper for the tests that start a program: this test EXE itself is the program that is started.
   Tests_LightCore.dpr calls RunAsChild first of all. With the switch --lstestchild it does one small job and ends, and DUnitX does not run.

   A child that must be watched creates a mutex with a name that the test chose. Windows removes the mutex when the process ends, however it ends.
   So ChildRuns answers for exactly this child, also when another copy of the test EXE runs.

   No child shows a window: each test starts it hidden or with CREATE_NO_WINDOW.
=============================================================================================================}

INTERFACE
{$IFDEF MSWINDOWS}

{ TRUE: this process was a child, and its job is done }
function RunAsChild: Boolean;

{ The parameters for a child of this EXE:
    echo <text>         writes the text to the output
    stderr <text>       writes the text to the error output
    bytes <hex>         writes these bytes to the output
    fill <n>            writes n bytes at once
    flood <ms>          writes without a pause until the time is over
    exit <code>         ends with this exit code
    env <names>         writes NAME=[value] for each name
    input               reads its input once and says what came
    console             writes how many processes use its console, and the handle of the console window (0 = none)
    wait <mutex> <ms>   creates the mutex, waits, ends
    capture <mutex>     runs "wait <mutex> 20000" with RunAndCapture, so it waits too
    report <file>       writes folder, environment, start flags and priority into a file }
function ChildArgs(CONST Job: string): string;

function NewChildName: string;
function ChildRuns(CONST MutexName: string): Boolean;

{ Waits until ChildRuns gives Wanted, at most MaxMs. FALSE when the time is over }
function WaitForChild(CONST MutexName: string; Wanted: Boolean; MaxMs: Integer): Boolean;

CONST
  REPORT_VARIABLE = 'LIGHTSABER_CHILD_TEST';     { "report" writes the value of this variable }
{$ENDIF}


IMPLEMENTATION
{$IFDEF MSWINDOWS}

USES
  Winapi.Windows, System.SysUtils, System.Classes, System.IOUtils,
  LightCore.Win.RunProgram;

CONST
  CHILD_SWITCH = '--lstestchild';


function ChildArgs(CONST Job: string): string;
begin
  Result:= CHILD_SWITCH + ' ' + Job;
end;


function NewChildName: string;
VAR Guid: TGUID;
begin
  CreateGUID(Guid);
  Result:= 'Local\LightSaberTest.' + GUIDToString(Guid);
end;


function ChildRuns(CONST MutexName: string): Boolean;
VAR Mutex: THandle;
begin
  Mutex:= OpenMutex(SYNCHRONIZE, FALSE, PChar(MutexName));
  Result:= Mutex <> 0;
  if Result
  then CloseHandle(Mutex);
end;


function WaitForChild(CONST MutexName: string; Wanted: Boolean; MaxMs: Integer): Boolean;
VAR Start: UInt64;
begin
  Start:= GetTickCount64;
  while ChildRuns(MutexName) <> Wanted do
   begin
    if GetTickCount64 - Start > UInt64(MaxMs) then EXIT(FALSE);
    Sleep(20);
   end;
  Result:= TRUE;
end;


{--------------------------------------------------------------------------------------------------
   THE JOBS OF THE CHILD
--------------------------------------------------------------------------------------------------}
procedure writeBytes(CONST Bytes: TBytes);
VAR Written: DWORD;
begin
  WriteFile(GetStdHandle(STD_OUTPUT_HANDLE), Bytes[0], Length(Bytes), Written, NIL);
end;


procedure writeHex(CONST Hex: string);
VAR
  Bytes: TBytes;
  i: Integer;
begin
  SetLength(Bytes, Length(Hex) div 2);
  for i:= 0 to High(Bytes) do
    Bytes[i]:= StrToInt('$' + Copy(Hex, i * 2 + 1, 2));
  writeBytes(Bytes);
end;


procedure fill(Count: Integer);
VAR
  Bytes: TBytes;
  i: Integer;
begin
  SetLength(Bytes, Count);
  for i:= 0 to Count - 1 do
    Bytes[i]:= Ord('a') + i mod 26;
  writeBytes(Bytes);
end;


{ Several threads, so that there is always one whose text waits in the pipe }
procedure flood(TimeMs: Integer);
VAR i: Integer;
begin
  for i:= 1 to 4 do
    TThread.CreateAnonymousThread(
      procedure
      begin
        while TRUE do fill(64 * 1024);
      end).Start;
  Sleep(TimeMs);
  TerminateProcess(GetCurrentProcess, 0);
end;


procedure printEnvironment;
VAR i: Integer;
begin
  for i:= 3 to ParamCount do
    Writeln(ParamStr(i) + '=[' + System.SysUtils.GetEnvironmentVariable(ParamStr(i)) + ']');
end;


procedure readInput;
VAR
  Buffer: array[0..15] of Byte;
  Got: DWORD;
  Worked: Boolean;
begin
  Got:= 0;
  Worked:= ReadFile(GetStdHandle(STD_INPUT_HANDLE), Buffer[0], SizeOf(Buffer), Got, NIL);
  Writeln('read=' + BoolToStr(Worked, TRUE) + ' bytes=' + IntToStr(Got));
end;


procedure printConsole;
VAR Ids: array[0..15] of DWORD;
begin
  Writeln(IntToStr(GetConsoleProcessList(@Ids[0], Length(Ids))) + ' ' + UIntToStr(GetConsoleWindow));
end;


procedure waitWithMutex(CONST MutexName: string; TimeMs: Integer);
VAR Mutex: THandle;
begin
  Mutex:= CreateMutex(NIL, FALSE, PChar(MutexName));
  Sleep(TimeMs);
  CloseHandle(Mutex);
end;


procedure report(CONST FileName: string);
VAR
  Startup: TStartupInfo;
  Window: string;
begin
  GetStartupInfo(Startup);
  if Startup.dwFlags AND STARTF_USESHOWWINDOW = 0
  then Window:= 'as usual'
  else Window:= IntToStr(Startup.wShowWindow);

  TFile.WriteAllText(FileName + '.tmp', GetCurrentDir + '|' + System.SysUtils.GetEnvironmentVariable(REPORT_VARIABLE) + '|' + Window + '|' + IntToStr(GetPriorityClass(GetCurrentProcess)));
  RenameFile(FileName + '.tmp', FileName);          { The test reads the file as soon as it exists }
end;


function RunAsChild: Boolean;
VAR Job: string;
begin
  Result:= SameText(ParamStr(1), CHILD_SWITCH);
  if NOT Result then EXIT;

  Job:= ParamStr(2);
  if Job = 'echo'    then Writeln(ParamStr(3)) else
  if Job = 'stderr'  then Writeln(ErrOutput, ParamStr(3)) else
  if Job = 'bytes'   then writeHex(ParamStr(3)) else
  if Job = 'fill'    then fill(StrToInt(ParamStr(3))) else
  if Job = 'flood'   then flood(StrToInt(ParamStr(3))) else
  if Job = 'exit'    then ExitCode:= StrToInt(ParamStr(3)) else
  if Job = 'env'     then printEnvironment else
  if Job = 'input'   then readInput else
  if Job = 'console' then printConsole else
  if Job = 'wait'    then waitWithMutex(ParamStr(3), StrToInt(ParamStr(4))) else
  if Job = 'capture' then RunAndCapture(ParamStr(0), ChildArgs('wait ' + ParamStr(3) + ' 20000'), '', 30000) else
  if Job = 'report'  then report(ParamStr(3))
  else ExitCode:= 99;
end;

{$ENDIF}
end.
