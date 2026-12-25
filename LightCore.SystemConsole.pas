UNIT LightCore.SystemConsole;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com

   Sets the foreground colour of the text that a console program writes, so that an error can be printed in
   red and a success message in green.
   SetConsoleColor is a procedure, so it is declared on every platform. Off Windows its body is empty and the
   console colour simply stays unchanged, which is cosmetic only and nothing depends on it.

   Converts the bytes that a console program wrote to a pipe into text (ConsoleOutputToStr, TConsoleDecoder). Windows only.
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

TYPE
  { The same as ConsoleOutputToStr, for output that arrives in pieces. A piece can end in the middle of a character: the decoder keeps that part for the next piece.
    The first bytes decide between UTF-16 and OEM, because the text must be shown while the program still runs.
    Bytes without any zero are taken as OEM at once. So UTF-16 without a byte order mark is not recognized when its first piece holds no Latin character and no line break. }
  TConsoleDecoder = class
  private
    FPending: TBytes;
    FDecided: Boolean;
    FUtf16  : Boolean;
    procedure decide(LastPiece: Boolean);
    function decode(CONST Bytes: TBytes): string;
  public
    function Add(CONST Bytes: TBytes): string;     { The text that is complete now. Can be '' }
    function Finish: string;                       { The rest, when the program has ended }
  end;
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


{ Zeros that do not prove UTF-16 yet: wait for more bytes, but not for more than MaxWait }
procedure TConsoleDecoder.decide(LastPiece: Boolean);
CONST MaxWait = 1024;
begin
  if (Length(FPending) < 2) AND NOT LastPiece then EXIT;

  if HasUtf16Mark(FPending) then
    begin
      FUtf16:= TRUE;
      Delete(FPending, 0, 2);
    end
  else
    begin
      FUtf16:= LooksLikeUtf16(FPending);
      if NOT FUtf16
      AND NOT LastPiece
      AND (Length(FPending) < MaxWait)
      AND HasZero(FPending) then EXIT;
    end;
  FDecided:= TRUE;
end;


function TConsoleDecoder.decode(CONST Bytes: TBytes): string;
begin
  if FUtf16
  then Result:= Utf16ToStr(Bytes, 0)
  else Result:= OemToStr(Bytes);
end;


function TConsoleDecoder.Add(CONST Bytes: TBytes): string;
VAR Complete: Integer;
begin
  FPending:= FPending + Bytes;

  if NOT FDecided then
    begin
      decide(FALSE);
      if NOT FDecided then EXIT('');
    end;

  Complete:= Length(FPending) - IncompleteCharBytes(FPending, FUtf16);
  Result  := decode(Copy(FPending, 0, Complete));
  FPending:= Copy(FPending, Complete, MaxInt);
end;


function TConsoleDecoder.Finish: string;
begin
  if NOT FDecided
  then decide(TRUE);
  Result  := decode(FPending);
  FPending:= NIL;
end;
{$ENDIF}


end.
