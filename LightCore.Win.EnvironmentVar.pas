UNIT LightCore.Win.EnvironmentVar;

{$IFNDEF MSWINDOWS}
  {$MESSAGE FATAL 'LightCore.Win.EnvironmentVar is Windows-only. Its package LightCore.Win builds for Win32 and Win64 only.'}
{$ENDIF}

{=============================================================================================================
   SYSTEM - Environment Variables

   2026.12.29

   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
==============================================================================================================

  Provides functions to read and write Windows environment variables, both for the current
  user (HKEY_CURRENT_USER) and machine-level (HKEY_LOCAL_MACHINE).

  Key features:
    - GetEnvironmentVars: Read environment variables from registry
    - SetEnvironmentVars: Write environment variables to registry and notify system of changes
    - ExpandEnvironmentStrings: Expand variables like %PATH% to their actual values
    - FindProgramOnPath: Find a program through the PATH variable
    - EnvironmentBlock, FreshEnvironmentBlock, EnvironmentBlockToList: The variables as one text, for a program that we start (LightCore.Win.RunProgram.pas)

  Notes:
    - Machine-level operations (User=False) require administrator privileges
    - Changes are broadcast to all top-level windows via WM_SETTINGCHANGE

   In this group:
     * LightVcl.Common.Shell.pas
     * LightVcl.Common.System.pas
     * LightVcl.Common.Window.pas
     * LightVcl.Common.WindowMetrics.pas
     * LightVcl.Common.ExecuteProc.pas
     * LightVcl.Common.ExecuteShell.pas

   Windows-only unit, package LightCore.Win. All functions return a value and are tied to Windows technology: GetEnvironmentVars and SetEnvironmentVars read and write the environment keys of the Windows registry, ExpandEnvironmentStrings expands the Windows %NAME% form, FindProgramOnPath uses PATHEXT, and CreateProcess takes the environment block. Off Windows an empty string or a FALSE would read as "the variable is not set" or "access denied", which is a silent wrong answer. A build for Android, macOS or iOS therefore stops at the top of this unit with a fatal compiler message. ListEnvironmentVars, which lists the variables of the process environment block, is in LightCore.EnvironmentVar.
=============================================================================================================}

INTERFACE
USES
   Winapi.Windows, Winapi.Messages,
   System.SysUtils, System.Classes, System.Win.Registry;


{ Expands environment variable references (e.g., %PATH%) in the input string.
  Raises EOSError if expansion fails. }
function ExpandEnvironmentStrings(CONST Vars: string): string;

{ Writes an environment variable to the registry and updates the current process.
  User=True writes to HKEY_CURRENT_USER (no admin required).
  User=False writes to HKEY_LOCAL_MACHINE (requires admin rights).
  A Value that holds a % sign is written as REG_EXPAND_SZ, so its %references% stay expandable; the process gets the expanded value.
  Returns True if the operation succeeded. }
function SetEnvironmentVars(CONST Name, Value: string; User: Boolean = True): Boolean;

{ Reads an environment variable from the registry and expands any embedded variables.
  User=True reads from HKEY_CURRENT_USER.
  User=False reads from HKEY_LOCAL_MACHINE.
  Returns empty string if variable not found or registry key cannot be opened. }
function GetEnvironmentVars(CONST Name: string; User: Boolean = True): string;

{ The full path of a program found through the PATH variable of this process, or ''.
  ExeName without an extension: each extension of PATHEXT is tried, in its order.
  The current folder is never searched, also not through an empty or relative entry of PATH. }
function FindProgramOnPath(CONST ExeName: string): string;


{ An environment block, as CreateProcess wants it with CREATE_UNICODE_ENVIRONMENT:
  NAME=VALUE entries, each closed by #0, the block closed by one more #0. }

{ The variables of this process }
function EnvironmentBlock: string;

{ What Windows gives to a program of this user that is started from the Start menu: none of the variables that this process got from the program that started it.
  '' when Windows does not tell. }
function FreshEnvironmentBlock: string;

{ The entries of a block as NAME=VALUE, without the entries of Windows that keep the current folder of each drive ('=C:=C:\...'). The caller frees the list. }
function EnvironmentBlockToList(CONST Block: string): TStringList;



IMPLEMENTATION

USES
   Winapi.UserEnv, System.StrUtils, LightCore.Types;


CONST
   REG_MACHINE_LOCATION = 'System\CurrentControlSet\Control\Session Manager\Environment';
   REG_USER_LOCATION    = 'Environment';


{---------------------------------------------------------------------------------------------------------------
   GetEnvironmentVars (single variable)

   Unlike System.SysUtils.GetEnvironmentVariable, which only reads the process environment, this function reads directly from the registry, where persistent environment variables are stored.
   For Win32 apps on Win64 systems, KEY_WOW64_64KEY may be needed for registry access.
   Tested on Windows 7 and later.
---------------------------------------------------------------------------------------------------------------}
function GetEnvironmentVars(CONST Name: string; User: Boolean = True): string;
VAR
  Reg: TRegistry;
  RawValue: string;
  ExpandedLen: Integer;
begin
  Result:= '';
  if Name = '' then EXIT;

  Reg:= TRegistry.Create(KEY_READ);
  TRY
    if User then
      begin
        Reg.RootKey:= HKEY_CURRENT_USER;
        if NOT Reg.OpenKeyReadOnly(REG_USER_LOCATION)
        then EXIT;
      end
    else
      begin
        Reg.RootKey:= HKEY_LOCAL_MACHINE;
        if NOT Reg.OpenKeyReadOnly(REG_MACHINE_LOCATION)
        then EXIT;
      end;

    RawValue:= Reg.ReadString(Name);
    if RawValue = '' then EXIT;

    { Expand environment variable references in the value.
      First call with nil buffer to get required size. }
    ExpandedLen:= WinApi.Windows.ExpandEnvironmentStrings(PChar(RawValue), NIL, 0);
    if ExpandedLen > 0 then
      begin
        SetLength(Result, ExpandedLen - 1);  { -1 because ExpandedLen includes null terminator }
        WinApi.Windows.ExpandEnvironmentStrings(PChar(RawValue), PChar(Result), ExpandedLen);
      end
    else
      Result:= RawValue;  { Fallback to raw value if expansion fails }
  FINALLY
    FreeAndNil(Reg);
  END;
end;


{---------------------------------------------------------------------------------------------------------------
   SetEnvironmentVars

   Writing to the registry makes the change persistent across reboots and available to newly started processes.
   The broadcast message may take some time to be processed by all applications.
   Tested on Windows 7.
---------------------------------------------------------------------------------------------------------------}
function SetEnvironmentVars(CONST Name, Value: string; User: Boolean = TRUE): Boolean;
VAR
  Reg: TRegistry;
  RegLocation: string;
  MsgResult: DWORD_PTR;
begin
  Result:= FALSE;
  if Name = '' then EXIT;

  if User
  then RegLocation:= REG_USER_LOCATION
  else RegLocation:= REG_MACHINE_LOCATION;

  Reg:= TRegistry.Create(KEY_WRITE);
  TRY
    if User
    then Reg.RootKey:= HKEY_CURRENT_USER
    else Reg.RootKey:= HKEY_LOCAL_MACHINE;

    { OpenKey with CanCreate=False - we don't want to create the Environment key }
    if NOT Reg.OpenKey(RegLocation, False)
    then EXIT;

    TRY
      { A value with a %reference% is stored as REG_EXPAND_SZ, the type Windows gives TEMP and Path: a REG_SZ holds no references to expand.
        https://learn.microsoft.com/en-us/windows/win32/sysinfo/registry-value-types }
      if Pos('%', Value) > 0 then
        begin
          Reg.WriteExpandString(Name, Value);
          { Update current process environment so changes are immediately visible. The process environment holds the expanded value. }
          SetEnvironmentVariable(PChar(Name), PChar(ExpandEnvironmentStrings(Value)));
        end
      else
        begin
          Reg.WriteString(Name, Value);
          SetEnvironmentVariable(PChar(Name), PChar(Value));
        end;

      { Broadcast to all top-level windows to refresh their environment.
        MSDN (Environment Variables): broadcast WM_SETTINGCHANGE with lParam set to the string
        "Environment" - for BOTH user and machine scope. Receivers (Explorer etc.) compare lParam
        against "Environment", so passing the machine registry path here would be ignored.
        SendMessageTimeout + SMTO_ABORTIFHUNG instead of SendMessage: a single hung top-level window
        must not block us forever (MSDN, WM_SETTINGCHANGE). }
      SendMessageTimeout(HWND_BROADCAST, WM_SETTINGCHANGE, 0, LPARAM(PChar('Environment')), SMTO_ABORTIFHUNG, 5000, @MsgResult);

      Result:= TRUE;
    EXCEPT
      { WriteString raises ERegistryException on access denied or other registry errors.
        Converted to FALSE because the documented contract of this function is a Boolean result. }
      on E: ERegistryException do
        Result:= FALSE;
    END;
  FINALLY
    FreeAndNil(Reg);
  END;
end;


{---------------------------------------------------------------------------------------------------------------
   ExpandEnvironmentStrings

   A wrapper around the Windows API ExpandEnvironmentStrings that handles buffer sizing automatically, for strings of any length.
   Example: ExpandEnvironmentStrings('%TEMP%\myfile.txt') returns 'C:\Users\...\AppData\Local\Temp\myfile.txt'
---------------------------------------------------------------------------------------------------------------}
function ExpandEnvironmentStrings(CONST Vars: string): string;
VAR
  Count: Integer;
  MaxLen: Integer;
begin
  if Vars = '' then EXIT('');

  MaxLen:= Length(Vars) + 32*KB;
  SetLength(Result, MaxLen);

  Count:= WinApi.Windows.ExpandEnvironmentStrings(PChar(Vars), PChar(Result), MaxLen);

  { If buffer was too small, reallocate with exact size needed }
  if Count > MaxLen then
    begin
      MaxLen:= Count + 1;
      SetLength(Result, MaxLen);
      Count:= WinApi.Windows.ExpandEnvironmentStrings(PChar(Vars), PChar(Result), MaxLen);
    end;

  { Count = 0 indicates an error }
  if Count = 0 then
    RaiseLastOSError(GetLastError, 'Error in ExpandEnvironmentStrings WinAPI - %1:s (%0:d)');

  { Count includes null terminator, so subtract 1 for final string length }
  SetLength(Result, Count - 1);
end;


{---------------------------------------------------------------------------------------------------------------
   FindProgramOnPath
---------------------------------------------------------------------------------------------------------------}

{ The full path of FileName in the first PATH folder that holds it. Not FileSearch: that one looks in the current folder first (System.SysUtils).
  An empty or relative PATH entry is skipped, because it leads to the current folder too. }
function searchPathFolders(CONST FileName: string): string;
VAR Entry, Folder: string;
begin
  for Entry in SplitString(System.SysUtils.GetEnvironmentVariable('PATH'), ';') do
   begin
    Folder:= Trim(StringReplace(Entry, '"', '', [rfReplaceAll]));
    if (Length(Folder) < 3)
    OR NOT (((Folder[2] = ':') AND CharInSet(Folder[3], ['\', '/'])) OR ((Folder[1] = '\') AND (Folder[2] = '\'))) then Continue;
    Result:= IncludeTrailingPathDelimiter(Folder) + FileName;
    if FileExists(Result) then EXIT;
   end;
  Result:= '';
end;


function FindProgramOnPath(CONST ExeName: string): string;
VAR
  Ext: string;
  Exts: TArray<string>;
begin
  Result:= '';
  if ExeName = '' then EXIT;

  { With an extension the name is searched as it is. When that finds nothing, the part behind the dot may belong to the name: "python3.11" is python3.11.exe }
  if ExtractFileExt(ExeName) <> '' then
   begin
    Result:= searchPathFolders(ExeName);
    if Result <> '' then EXIT;
   end;

  Exts:= TArray<string>(SplitString(System.SysUtils.GetEnvironmentVariable('PATHEXT'), ';'));
  if Length(Exts) = 0
  then Exts:= ['.COM', '.EXE', '.BAT', '.CMD'];
  for Ext in Exts do
    if Ext <> '' then
     begin
      Result:= searchPathFolders(ExeName + Ext);
      if Result <> '' then EXIT;
     end;
end;


{---------------------------------------------------------------------------------------------------------------
   The environment block
---------------------------------------------------------------------------------------------------------------}

{ A copy of the block, with its closing #0 }
function textOfBlock(Block: PChar): string;
VAR
  Cursor: PChar;
  Entry: string;
  Raw: TStringBuilder;
begin
  Raw:= TStringBuilder.Create;
  TRY
    Cursor:= Block;
    while Cursor^ <> #0 do
     begin
      Entry:= Cursor;
      Inc(Cursor, Length(Entry) + 1);
      Raw.Append(Entry).Append(#0);
     end;
    Raw.Append(#0);
    Result:= Raw.ToString;
  FINALLY
    FreeAndNil(Raw);
  END;
end;


function EnvironmentBlock: string;
VAR Block: PChar;
begin
  Block:= GetEnvironmentStrings;
  if Block = NIL
  then RaiseLastOSError;
  TRY
    Result:= textOfBlock(Block);
  FINALLY
    FreeEnvironmentStrings(Block);
  END;
end;


function FreshEnvironmentBlock: string;
VAR
  Token: THandle;
  Block: Pointer;
begin
  Result:= '';
  if NOT OpenProcessToken(GetCurrentProcess, TOKEN_QUERY OR TOKEN_DUPLICATE, Token) then EXIT;
  TRY
    if NOT CreateEnvironmentBlock(Block, Token, FALSE) then EXIT;     { FALSE = nothing from this process }
    TRY
      Result:= textOfBlock(PChar(Block));
    FINALLY
      DestroyEnvironmentBlock(Block);
    END;
  FINALLY
    CloseHandle(Token);
  END;
end;


function EnvironmentBlockToList(CONST Block: string): TStringList;
VAR Start, Stop: Integer;
begin
  Result:= TStringList.Create;
  Start:= 1;
  while (Start <= Length(Block)) AND (Block[Start] <> #0) do
   begin
    Stop:= Start;
    while (Stop <= Length(Block)) AND (Block[Stop] <> #0) do Inc(Stop);
    if Block[Start] <> '='
    then Result.Add(Copy(Block, Start, Stop - Start));
    Start:= Stop + 1;
   end;
end;


end.
