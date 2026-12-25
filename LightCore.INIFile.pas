UNIT LightCore.INIFile;

{=============================================================================================================
   2026.12.22
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  Features:
     * Extends the capabilities of TIniFile.
     * We don't need to provide a section name (except for the constructor). All values are written to that single section.
     * Provides a lots of overloads where we don't need to provide a section name, in preparation for TIniFileApp


  Reminder: TIniFile limitations:
     - Cannot put spaces at the beginning of a 'value'. The spaces will be trimmed. This behavior does not happen if you use a TMemInifile.      https://stackoverflow.com/questions/3702647/reading-inifile-to-stringlist-problem-spaces-problem
     - Cannot handle quotes and enters
     - Issues with Unicode strings
     Some of these limitations are not in TMemIniFile.
=============================================================================================================}

INTERFACE

USES
   System.SysUtils, System.UITypes, System.IniFiles, System.IOUtils; //, LightCore, LightCore.Time;

TYPE
  FontStruct = record
    Name  : string;
    Size  : Integer;
    Style : TFontStyles;   { Set of TFontStyle - can hold multiple styles like [fsBold, fsItalic] }
    Color : TColor;
  end;

TYPE
{
  BUG: stackoverflow.com/questions/20419347/delphi-inifiles-readdatetime
  The date format will not depend anymore on user's regional settings
  This method cannot be simply named Write because it will conflict with Write(Real).
  I had a case where it wrote Write(2.0) to the ini file as a date (1900-01-01)
  The Default MUST be in the 0.0 format otherwise the wrong function will be called (the one for integer) }
 { Extends TIniFile to handle dates using float format (independent of regional settings).
   See: stackoverflow.com/questions/20419347/delphi-inifiles-readdatetime }
 TIniFileDt = class(TIniFile)
  public
    function  ReadDate (CONST Section, Ident: string; Default: TDateTime): TDateTime; reintroduce;
    procedure WriteDate(CONST Section, Ident: string; Value  : TDateTime);            reintroduce;
    function  ReadFloat(CONST Section, Ident: string; Default: Double): Double;       override;   // Also reads a number saved with the other decimal separator. See IniStrToFloat.
  end;


 TIniFileEx = class(TIniFile)        // Old name: TCubicIniFile
  protected
    FSection: string;
  public
    constructor Create (CONST SectionName, FileName: string);                    virtual;

    {$IFDEF MSWINDOWS}
    function  ReadString (CONST Section, Ident, Default: string): string;        override;   // Repairs the RTL's silent 2047-char cut. See implementation.
    procedure WriteString(CONST Section, Ident, Value: string);                  override;   // Skips a value that the file already holds. See implementation.
    {$ENDIF}
    function  ReadFloat  (CONST Section, Ident: string; Default: Double): Double; override;  // Also reads a number saved with the other decimal separator. See IniStrToFloat.

    function  ValueExists(CONST Ident: string): Boolean;                         reintroduce; overload;

    { Data/Time }
    function  ReadDate   (CONST Ident: string; Default: TDateTime): TDateTime;   reintroduce; overload;
    procedure WriteDate  (CONST Ident: string;   Value: TDateTime);              reintroduce; overload;

    { String }
    function  Read       (CONST Ident: string; Default: string): string;         overload;
    procedure Write      (const Ident, Value: String);                           overload;

    { Integer }
    function  Read       (const Ident: string; Default: Integer= 0): Integer;    overload;
    procedure Write      (const Ident: string;   Value: Integer);                overload;

    { Bool }
    function  Read       (CONST Ident: string; Default: Boolean= TRUE): Boolean; overload;
    procedure Write      (const Ident: string;   Value: Boolean);                overload;

    function  ReadFont   (CONST Ident: string): FontStruct;
    procedure WriteFont  (CONST Ident: string; Font: FontStruct);

    { Float }
    function  Read       (const Ident: string; Default: Double): Double;         overload;
    procedure Write      (const Ident: string;   Value: Double);                 overload;
  end;


function IniStrToFloat(CONST s: string; Default: Double): Double;    { Reads a number that TIniFile.WriteFloat saved on a PC with any decimal separator }


IMPLEMENTATION

USES
   {$IFDEF MSWINDOWS} Winapi.Windows, {$ENDIF}
   LightCore.IO;


{ TIniFile.WriteFloat saves with FloatToStr, so the file holds the decimal separator that Windows had at that moment.
  TIniFile.ReadFloat reads with StrToFloat and silently returns Default when that separator is not the one of today
  (System.IniFiles.pas, TCustomIniFile.ReadFloat): the user changed the regional settings, or the file comes from another PC.
  FloatToStr never writes a thousand separator, so a comma in the text can only be the decimal separator.
  The second try is for a PC whose separator is neither a point nor a comma. }
function IniStrToFloat(CONST s: string; Default: Double): Double;
begin
 if NOT TryStrToFloat(StringReplace(s, ',', '.', [rfReplaceAll]), Result, TFormatSettings.Invariant)
 AND NOT TryStrToFloat(s, Result)
 then Result:= Default;
end;



{-------------------------------------------------------------------------------------------------------------
   MAIN
-------------------------------------------------------------------------------------------------------------}
constructor TIniFileEx.Create(CONST SectionName, FileName: string);
begin
 VAR Dir:= ExtractFilePath(FileName);
 if Dir <> ''
 then TDirectory.CreateDirectory(Dir);  // Make sure the path exists otherwise we get an error. Empty Dir = relative filename (current dir) — nothing to create; CreateDirectory('') would raise.
 inherited Create(FileName);
 FSection:= SectionName;
end;


{$IFDEF MSWINDOWS}
{ Repairs a silent data-loss bug in the RTL.
  TIniFile.ReadString reads into a fixed 'Buffer: array[0..2047] of Char' (C:\Delphi\Delphi 13\source\rtl\common\System.IniFiles.pas, TIniFile.ReadString),
  so any value longer than 2047 characters comes back CUT - and the next save writes the cut value back over the good one, so the loss is permanent.
  The API reports the truncation: it returns nSize-1 when the buffer was too small
  (learn.microsoft.com/en-us/windows/win32/api/winbase/nf-winbase-getprivateprofilestringw), so we simply grow the buffer and read again.
  A value under 2047 chars still costs exactly one API call, as before.
  Only TIniFile on Windows has the cut; on the other platforms TIniFile descends from TMemIniFile, which reads whole lines. }
function TIniFileEx.ReadString(CONST Section, Ident, Default: string): string;
CONST
   InitialSize = 2048;         { Same size the RTL uses, so the common (short) value is read in a single call }
   MaxSize     = 1024*1024;    { Safety stop. A single INI value of one million chars is a bug, not a setting }
VAR
   Buffer  : string;
   Size    : Integer;
   Returned: Integer;
begin
 Size:= InitialSize;
 REPEAT
   SetLength(Buffer, Size);
   Returned:= Integer(GetPrivateProfileString(PChar(Section), PChar(Ident), PChar(Default), PChar(Buffer), Size, PChar(FileName)));
   { A returned length that fills the buffer means it was probably truncated -> read again into a bigger one.
     Size-2 (not just Size-1) because with an empty Ident the API returns nSize-2 when it truncates the key-name list. }
   if (Returned < Size-2)
   or (Size >= MaxSize)
   then BREAK;
   Size:= Size * 4;
 UNTIL FALSE;

 SetLength(Buffer, Returned);
 Result:= Buffer;
end;


{ Skips a write when the file already holds the same value.
  Each WritePrivateProfileString call rewrites the file, and the next access to the file waits while the antivirus scans it:
  about 4 ms per write in AppData with Windows Defender, against 0.15 ms in a folder on Defender's exclusion list.
  A program that saves all its settings at close mostly writes values that did not change (DNA Baser: 264 of 283 writes, 1.2 s).
  The read uses the ReadString override above, so values longer than 2047 characters compare whole.
  Every typed write of TCustomIniFile (WriteInteger, WriteBool, WriteFloat, WriteDate...) calls this virtual WriteString.
  Side effect: an unchanged value written to a read-only file no longer raises EIniFileException. }
procedure TIniFileEx.WriteString(CONST Section, Ident, Value: string);
CONST
   NotInFile = #1'NotInFile'#1;    { Returned for a missing key. No real value is equal to it, so a missing key is always written, even with an empty value }
begin
 if ReadString(Section, Ident, NotInFile) = Value
 then EXIT;
 inherited WriteString(Section, Ident, Value);
end;
{$ENDIF}




{---------------
   FONT
---------------}

{ Reads font settings from INI file. Returns defaults if font entry not found. }
function TIniFileEx.ReadFont(CONST Ident: string): FontStruct;
begin
 if ValueExists(FSection, Ident+ 'Name')
 then
   begin
     Result.Name  := ReadString (FSection, Ident+ 'Name',  'Arial');
     Result.Color := TColor     (ReadInteger(FSection, Ident+ 'Color', 0));
     Result.Size  := ReadInteger(FSection, Ident+ 'Size',  8);
     Result.Style := TFontStyles(Byte(ReadInteger(FSection, Ident+ 'Style', 0)));
   end
 else
   begin
     { Return sensible defaults }
     Result.Name  := 'Arial';
     Result.Color := TColor(0);   { clBlack }
     Result.Size  := 8;
     Result.Style := [];
   end;
end;

{ Writes font settings to INI file.
  Note: Writes empty string for Ident so TIniFileVCL.ReadFont can find the font by identifier. }
procedure TIniFileEx.WriteFont(CONST Ident: string; Font: FontStruct);
begin
  WriteString (FSection, Ident,            '');
  WriteString (FSection, Ident + 'Name',   Font.Name);
  WriteInteger(FSection, Ident + 'Color',  Font.Color);
  WriteInteger(FSection, Ident + 'Size',   Font.Size);
  WriteInteger(FSection, Ident + 'Style',  Byte(Font.Style));
end;



{---------------
   DATE
---------------}
function TIniFileEx.ReadDate(const Ident: string; Default: TDateTime): TDateTime;
begin
  Result:= inherited ReadDate(FSection, Ident, Default);
end;

procedure TIniFileEx.WriteDate(const Ident: string; Value: TDateTime);
begin
  inherited writedate(FSection, Ident, Value);
end;







{----------------------
   DEFAULT OVERLOADS
----------------------}

function TIniFileEx.ValueExists(const Ident: string): Boolean;
begin
 Result:= inherited ValueExists(FSection, Ident);
end;



function TIniFileEx.Read(const Ident: string; Default: Boolean= TRUE): Boolean;
begin
 Result:= inherited ReadBool(FSection, Ident, Default);
end;

procedure TIniFileEx.Write(const Ident: string; Value: Boolean);
begin
 inherited WriteBool(FSection, Ident, Value);
end;



function TIniFileEx.Read(CONST Ident: string; Default: Integer= 0): Integer;
begin
 Result:= inherited ReadInteger(FSection, Ident, Default);
end;

procedure TIniFileEx.Write(CONST Ident: string; Value: Integer);
begin
  inherited WriteInteger(FSection, Ident, Value);
end;




function TIniFileEx.Read(CONST Ident: string; Default: string): string;
begin
 Result:= ReadString(FSection, Ident, Default);    { Not 'inherited': that call would start in TIniFile and miss the 2047-char repair of our ReadString override }
end;

procedure TIniFileEx.Write(const Ident, Value: String);
begin
 WriteString(FSection, Ident, Value);              { Not 'inherited': that call would start in TIniFile and miss the skip of our WriteString override }
end;



function TIniFileEx.Read(const Ident: string; Default: Double): Double;
begin
 Result:= ReadFloat(FSection, Ident, Default);     { Not 'inherited': that call would start in TIniFile and miss our ReadFloat override }
end;


function TIniFileEx.ReadFloat(CONST Section, Ident: string; Default: Double): Double;
begin
 Result:= IniStrToFloat(ReadString(Section, Ident, ''), Default);
end;


procedure TIniFileEx.Write(const Ident: string; Value: Double);
begin
 inherited WriteFloat(FSection, Ident, Value);
end;









{-------------------------------------------------------------------------------------------------------------
   TIniFileDt
   Overrides date read/write to use float format (independent of regional settings).
-------------------------------------------------------------------------------------------------------------}
function TIniFileDt.ReadDate(const Section, Ident: string; Default: TDateTime): TDateTime;
begin
  Result:= TDateTime(ReadFloat(Section, Ident, Default));
end;


procedure TIniFileDt.WriteDate(const Section, Ident: string; Value: TDateTime);
begin
  WriteFloat(Section, Ident, Value);
end;


function TIniFileDt.ReadFloat(CONST Section, Ident: string; Default: Double): Double;
begin
  Result:= IniStrToFloat(ReadString(Section, Ident, ''), Default);
end;



end.

