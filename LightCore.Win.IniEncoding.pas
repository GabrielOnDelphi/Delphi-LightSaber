UNIT LightCore.Win.IniEncoding;

{$IFNDEF MSWINDOWS}
  {$MESSAGE FATAL 'LightCore.Win.IniEncoding is Windows-only. Its package LightCore.Win builds for Win32 and Win64 only.'}
{$ENDIF}

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Turns an INI file into UTF-16 with a byte order mark, once, before the program reads it.

   Why: TIniFile calls WritePrivateProfileString. That function writes Unicode only into a file that is Unicode already, otherwise it writes ANSI:
     https://learn.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-writeprivateprofilestringw
     So in an ANSI file a Greek letter is lost when the program saves it, and a letter that an editor saved as UTF-8 is read wrong.
   TIniFile, TMemIniFile and TIniFileEx (LightCore.INIFile.pas) read UTF-16 with a byte order mark.

   How to use it, in the .dpr:
     ConvertIniToUtf16(IniFileOfApp(AppName), 'Local\' + AppName + '.IniToUtf16');   // Before TAppData.Create, which reads the INI file
     AppData:= TAppData.Create(AppName);
     MakeUtf16Ini(AppData.IniFile);                                                  // Only on the first start: a file that exists stays
     Then log Problem of the conversion.

   ConvertIniToUtf16, the rules:
     - A file that starts with the mark of UTF-16 LE is not touched.
     - The old file is copied beside it first: "<name> - before UTF-16.ini". An older copy is never overwritten: the next one gets a number.
     - The new text goes into "<name>.ini.utf16", is read back, and takes the place of the old file in one step (AtomicReplaceFileEx).
       When a step fails, the old file stays as it was, and Problem says why. The program can go on with the old file.
     - A mutex lets one copy of the program convert at a time. The second one finds the file converted.
     - It never raises.

   How an old file is read (IniToText):
     - UTF-16 BE or UTF-8 with a mark: as the mark says.
       A file with the mark of UTF-8 that holds an ANSI letter too is read line by line, by the rule for ANSI below. The mark is left out.
     - No mark and the whole file is valid UTF-8 (plain ASCII too): UTF-8.
     - Otherwise ANSI, as Windows reads it. Each line that is valid UTF-8 is still read as UTF-8:
       a user typed a path in a UTF-8 editor, and later the program wrote an ANSI letter into another line.
       Not with a code page of 2 bytes per letter (Chinese, Japanese, Korean): there a short ANSI word can look like valid UTF-8.
     - A file with a zero character is refused: it is damaged, or UTF-16 without a mark.

   MakeUtf16Ini makes the INI file of the first start. It must run after TAppData.Create, which knows by the missing file that this is the first start.

   Windows-only unit, package LightCore.Win: ANSI code pages and WritePrivateProfileString exist on no other platform. A build for Android, macOS or iOS stops at the top of this unit with a fatal compiler message.
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, System.SysUtils;

TYPE
  TIniState = (
    isNoFile,         { Nothing to convert }
    isUtf16,          { It is UTF-16 already }
    isConverted,      { Backup holds the full path of the copy of the old file }
    isFailed);        { Problem says why. The old file is as it was }

  TIniConversion = record
    State  : TIniState;
    Backup : string;
    Problem: string;
  end;

{ The INI file that TAppDataCore.IniFile gives after TAppData.Create. This one is known before. }
function IniFileOfApp(CONST AppName: string): string;

{ MutexName: the same name in each copy of the program, for example 'Local\MyApp.IniToUtf16'.
  CodePage : how to read a file that is not Unicode; CP_ACP = the ANSI code page of this Windows }
function ConvertIniToUtf16(CONST IniFile, MutexName: string; CodePage: Cardinal= CP_ACP): TIniConversion;
function IniToText(CONST Bytes: TBytes; CodePage: Cardinal; OUT Text, Problem: string): Boolean;

{ Makes an INI file that holds only the mark. FALSE when the file exists already or cannot be made; an existing file is not touched. }
function MakeUtf16Ini(CONST IniFile: string): Boolean;


IMPLEMENTATION

USES
  System.IOUtils, LightCore.IO, LightCore.TextFile;

CONST
  MUTEX_WAIT_MS = 5000;
  MAX_BACKUPS   = 99;


function IniFileOfApp(CONST AppName: string): string;
VAR ExeFolder: string;
begin
  ExeFolder:= ExtractFilePath(ParamStr(0));
  if FileExists(ExeFolder + 'portable.marker')         { Portable mode, as in TAppDataCore.Create (LightCore.AppData.pas) }
  then Result:= ExeFolder + AppName + '.ini'
  else Result:= TPath.Combine(TPath.Combine(TPath.GetHomePath, AppName), AppName + '.ini');
end;


{--------------------------------------------------------------------------------------------------
   READ THE OLD TEXT
--------------------------------------------------------------------------------------------------}

{ FALSE when the bytes are not valid in this code page (only when Strict) }
function decode(CONST Bytes: TBytes; First, Count: Integer; CodePage: Cardinal; Strict: Boolean; OUT Text: string): Boolean;
VAR
  Flags: DWORD;
  Len: Integer;
begin
  Text:= '';
  if Count = 0 then EXIT(TRUE);
  if Strict
  then Flags:= MB_ERR_INVALID_CHARS
  else Flags:= 0;
  Len:= MultiByteToWideChar(CodePage, Flags, @Bytes[First], Count, NIL, 0);
  if Len = 0 then EXIT(FALSE);
  SetLength(Text, Len);
  Result:= MultiByteToWideChar(CodePage, Flags, @Bytes[First], Count, PChar(Text), Len) = Len;
end;


{ Each line on its own: UTF-8 when it is valid, else CodePage }
function decodeLines(CONST Bytes: TBytes; First: Integer; CodePage: Cardinal): string;
VAR
  Start, i: Integer;
  Line: string;
begin
  Result:= '';
  Start:= First;
  for i:= First to High(Bytes) do
    if (Bytes[i] = 10) OR (i = High(Bytes)) then
     begin
      if NOT decode(Bytes, Start, i - Start + 1, CP_UTF8, TRUE, Line)
      then decode(Bytes, Start, i - Start + 1, CodePage, FALSE, Line);
      Result:= Result + Line;
      Start:= i + 1;
     end;
end;


function hasMark(CONST Bytes, Mark: TBytes): Boolean;
begin
  Result:= (Length(Bytes) >= Length(Mark)) AND CompareMem(@Bytes[0], @Mark[0], Length(Mark));
end;


function IniToText(CONST Bytes: TBytes; CodePage: Cardinal; OUT Text, Problem: string): Boolean;
VAR
  First: Integer;
  Info: TCPInfo;
begin
  Text:= '';
  Problem:= '';

  if hasMark(Bytes, TEncoding.BigEndianUnicode.GetPreamble) then
    if Odd(Length(Bytes))
    then Problem:= 'it ends in the middle of a letter'
    else Text:= TEncoding.BigEndianUnicode.GetString(Bytes, 2, Length(Bytes) - 2)
  else
   begin
    First:= 0;
    if hasMark(Bytes, TEncoding.UTF8.GetPreamble)
    then First:= Length(TEncoding.UTF8.GetPreamble);

    if NOT decode(Bytes, First, Length(Bytes) - First, CP_UTF8, TRUE, Text) then
      if GetCPInfo(CodePage, Info) AND (Info.MaxCharSize = 1)
      then Text:= decodeLines(Bytes, First, CodePage)
      else
        if NOT decode(Bytes, First, Length(Bytes) - First, CodePage, FALSE, Text)
        then Problem:= 'its letters cannot be read in the code page ' + IntToStr(CodePage);
   end;

  if (Problem = '') AND (Pos(#0, Text) > 0)
  then Problem:= 'it holds zero characters';
  Result:= Problem = '';
end;


{--------------------------------------------------------------------------------------------------
   FILES
--------------------------------------------------------------------------------------------------}

{ Copies the old file beside it. A copy with the same bytes is used again: a conversion that fails at every start makes one copy, not one per start. }
function backUp(CONST IniFile: string; CONST Bytes: TBytes): string;
VAR Nr: Integer;
begin
  for Nr:= 1 to MAX_BACKUPS do
   begin
    Result:= ChangeFileExt(IniFile, '') + ' - before UTF-16';
    if Nr > 1
    then Result:= Result + ' (' + IntToStr(Nr) + ')';
    Result:= Result + ExtractFileExt(IniFile);

    if NOT FileExists(Result) then
     begin
      BytesToFileFlushed(Result, Bytes);
      if SameBytes(TFile.ReadAllBytes(Result), Bytes) then EXIT;
      raise EInOutError.Create('the copy of the old file is not complete: ' + Result);
     end;
    if SameBytes(TFile.ReadAllBytes(Result), Bytes) then EXIT;
   end;
  raise EInOutError.Create('there are ' + IntToStr(MAX_BACKUPS) + ' copies of old files already');
end;


{--------------------------------------------------------------------------------------------------
   CONVERT
--------------------------------------------------------------------------------------------------}

{ Runs inside the mutex. Raises when a step fails; the old file is then as it was. }
procedure convert(CONST IniFile: string; CodePage: Cardinal; VAR Conversion: TIniConversion);
VAR
  Old, New: TBytes;
  Text, Problem, TempFile: string;
begin
  Old:= TFile.ReadAllBytes(IniFile);
  if HasUtf16Mark(Old) then
   begin
    Conversion.State:= isUtf16;
    EXIT;
   end;
  if NOT IniToText(Old, CodePage, Text, Problem)
  then raise EInOutError.Create(Problem);

  Conversion.Backup:= backUp(IniFile, Old);
  New:= TEncoding.Unicode.GetPreamble + TEncoding.Unicode.GetBytes(Text);
  TempFile:= IniFile + '.utf16';
  TRY
    BytesToFileFlushed(TempFile, New);
    if NOT SameBytes(TFile.ReadAllBytes(TempFile), New)
    then raise EInOutError.Create('the new file is not complete');
    if NOT SameBytes(TFile.ReadAllBytes(IniFile), Old)
    then raise EInOutError.Create('another program changed the file at the same moment');
    AtomicReplaceFileEx(TempFile, IniFile);
  EXCEPT
    System.SysUtils.DeleteFile(TempFile);
    raise;
  END;
  Conversion.State:= isConverted;
end;


function ConvertIniToUtf16(CONST IniFile, MutexName: string; CodePage: Cardinal= CP_ACP): TIniConversion;
VAR Mutex: THandle;
begin
  Assert(MutexName <> '', 'ConvertIniToUtf16: a mutex without a name stops nobody');
  Result:= Default(TIniConversion);          { isNoFile }
  if NOT FileExists(IniFile) then EXIT;
  TRY
    Mutex:= CreateMutex(NIL, FALSE, PChar(MutexName));
    if Mutex = 0
    then RaiseLastOSError;
    TRY
      case WaitForSingleObject(Mutex, MUTEX_WAIT_MS) of
        WAIT_OBJECT_0, WAIT_ABANDONED: ;     { Abandoned: the other program ended in the middle. The file is the old or the new one, never half of it }
        else raise EInOutError.Create('another program converts it for more than ' + IntToStr(MUTEX_WAIT_MS div 1000) + ' seconds');
      end;
      TRY
        convert(IniFile, CodePage, Result);
      FINALLY
        ReleaseMutex(Mutex);
      END;
    FINALLY
      CloseHandle(Mutex);
    END;
  EXCEPT
    on E: Exception do                       { Every kind: the program must start. The caller logs Problem }
     begin
      Result.State  := isFailed;
      Result.Problem:= 'The settings file could not be converted to UTF-16 (' + IniFile + '): ' + E.Message;
     end;
  END;
end;


function MakeUtf16Ini(CONST IniFile: string): Boolean;
VAR
  Handle: THandle;
  Mark: TBytes;
  Written: DWORD;
begin
  Handle:= CreateFile(PChar(IniFile), GENERIC_WRITE, 0, NIL, CREATE_NEW, FILE_ATTRIBUTE_NORMAL, 0);
  if Handle = INVALID_HANDLE_VALUE then EXIT(FALSE);
  TRY
    Mark:= TEncoding.Unicode.GetPreamble;
    Result:= Winapi.Windows.WriteFile(Handle, Mark[0], Length(Mark), Written, NIL) AND (Integer(Written) = Length(Mark));
  FINALLY
    CloseHandle(Handle);
  END;
end;


end.
