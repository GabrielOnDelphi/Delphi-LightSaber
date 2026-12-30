UNIT LightCore.SystemConsole;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com

   Sets the foreground colour of the text that a console program writes, so that an error can be printed in
   red and a success message in green.
   SetConsoleColor is a procedure, so it is declared on every platform. Off Windows its body is empty and the
   console colour simply stays unchanged, which is cosmetic only and nothing depends on it.

   Converts the bytes that a console program wrote to a pipe into text (ConsoleOutputToStr). Windows only.
   The general conversions (UTF-16, OEM code page) are in LightCore.TextFile.pas.

   Reads the standard input to its end and writes text as UTF-8 to the standard output (ReadStdInput, WriteStdOutput). Windows only.
=============================================================================================================}

INTERFACE
USES
   {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
   System.Classes, System.SysUtils, System.UITypes;


procedure SetConsoleColor(AColor: TColor);

{$IFDEF MSWINDOWS}
{ The console character attribute (FOREGROUND_* bits) that SetConsoleColor writes for AColor }
function ConsoleColorAttribute(AColor: TColor): Word;

{ The text that a console program wrote to a pipe, as raw bytes: UTF-16 (sfc.exe) or the OEM code page (most programs) }
function ConsoleOutputToStr(CONST Bytes: TBytes): string;

{ All bytes that another program or a file sends to the standard input of this program. It waits until the sender closes its end.
  Empty when the standard input is a console: nobody types there, so it does not wait. }
function ReadStdInput: TBytes;

{ Writes the text as UTF-8, without a byte order mark. Writeln would use the code page of the console and lose characters. Raises EWriteError when it cannot write }
procedure WriteStdOutput(CONST Text: string);
{$ENDIF}


IMPLEMENTATION

{$IFDEF MSWINDOWS}
USES
   LightCore.TextFile;
{$ENDIF}


{$IFDEF MSWINDOWS}
function ConsoleColorAttribute(AColor: TColor): Word;
begin
  case AColor of
    TColors.Red:    Result:= FOREGROUND_RED or FOREGROUND_INTENSITY;
    TColors.Green:  Result:= FOREGROUND_GREEN or FOREGROUND_INTENSITY;
    TColors.Blue:   Result:= FOREGROUND_BLUE or FOREGROUND_INTENSITY;
    TColors.Maroon: Result:= FOREGROUND_RED;   { $000080, dark red: console colour 4. https://learn.microsoft.com/en-us/windows-server/administration/windows-commands/color }
    TColors.Purple: Result:= FOREGROUND_RED or FOREGROUND_BLUE or FOREGROUND_INTENSITY;
    TColors.Aqua:   Result:= FOREGROUND_GREEN or FOREGROUND_BLUE or FOREGROUND_INTENSITY;
  else
    Result:= FOREGROUND_RED or FOREGROUND_GREEN or FOREGROUND_BLUE;  { White/default for unsupported colors }
  end;
end;
{$ENDIF}


{ Change the color of console output.
  Source: https://stackoverflow.com/questions/57980596/change-text-color-in-delphi-console-application }
procedure SetConsoleColor(AColor: TColor);
{$IFDEF MSWINDOWS}
VAR
  hConsole: THandle;
begin
  hConsole:= GetStdHandle(STD_OUTPUT_HANDLE);
  if hConsole = INVALID_HANDLE_VALUE
  then EXIT;

  SetConsoleTextAttribute(hConsole, ConsoleColorAttribute(AColor));
end;
{$ELSE}
begin
end;
{$ENDIF}


{$IFDEF MSWINDOWS}
{ A console program can write UTF-16 to a pipe, with or without a byte order mark (sfc.exe and "cmd.exe /U" write none). }
function ConsoleOutputToStr(CONST Bytes: TBytes): string;
begin
  if HasUtf16Mark (Bytes) then EXIT(Utf16ToStr(Bytes, 2));
  if LooksLikeUtf16(Bytes) then EXIT(Utf16ToStr(Bytes, 0));
  Result:= OemToStr(Bytes);
end;
{$ENDIF}


{$IFDEF MSWINDOWS}
function ReadStdInput: TBytes;
VAR
  Stream: THandleStream;
  Buffer: TBytes;
  Count: Integer;
begin
  Result:= NIL;
  if GetFileType(GetStdHandle(STD_INPUT_HANDLE)) = FILE_TYPE_CHAR then EXIT;
  SetLength(Buffer, 65536);
  Stream:= THandleStream.Create(GetStdHandle(STD_INPUT_HANDLE));      { It does not close the handle }
  TRY
    repeat
      Count:= Stream.Read(Buffer, Length(Buffer));
      if Count > 0
      then Result:= Result + Copy(Buffer, 0, Count);
    until Count <= 0;
  FINALLY
    FreeAndNil(Stream);
  END;
end;


procedure WriteStdOutput(CONST Text: string);
VAR
  Bytes: TBytes;
  Stream: THandleStream;
begin
  Bytes := TEncoding.UTF8.GetBytes(Text);
  Stream:= THandleStream.Create(GetStdHandle(STD_OUTPUT_HANDLE));
  TRY
    Stream.WriteBuffer(Bytes, Length(Bytes));
  FINALLY
    FreeAndNil(Stream);
  END;
end;
{$ENDIF}


end.
