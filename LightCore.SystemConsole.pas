UNIT LightCore.SystemConsole;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com

   Sets the foreground colour of the text that a console program writes, so that an error can be printed in
   red and a success message in green.
   SetConsoleColor is a procedure, so it is declared on every platform. Off Windows its body is empty and the
   console colour simply stays unchanged, which is cosmetic only and nothing depends on it.

   Converts the bytes that a console program wrote to a pipe into text (ConsoleOutputToStr). Windows only.
   The general conversions (UTF-16, OEM code page) are in LightCore.TextFile.pas.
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


end.
