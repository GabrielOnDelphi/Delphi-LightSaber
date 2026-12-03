UNIT LightCore.WrapString;

{=============================================================================================================
   2026.12.03
   www.GabrielMoraru.com
==============================================================================================================

   Wraps and truncates strings

   !!!!!!!!!!!!!!
   see also: https://stackoverflow.com/questions/28603463/how-can-i-do-autosize-item-height-in-listview-for-variable-multirow-long-text-wi



=============================================================================================================}

INTERFACE

USES System.SysUtils, System.Classes;

 function  WrapStringForced (CONST s: string; MaxRowLength: integer): string; {old name WrapString }           { Makes sure that none of the lines of 's' is longer than RowLenght chars }     { Also exists: System.SysUtils.WrapText }
 function  WrapStringForcedA(CONST s: AnsiString; MaxRowLength: integer): AnsiString;

 function  UnWrapString     (CONST s: string): string;
 function  UnwrapText       (      s: string; Separators: string; RemoveExtraEnters, AddExtraSpace: Boolean): string;

 function TruncateToWord    (CONST s: string; MaxChars: Integer): string;
 function ShortenString     (CONST s: string; MaxLength: Integer): string;    { Cuts the middle out: '123..789'. For a file path. Also exists: LightCore.IO.ShortenFileName, FileCtrl.MinimizeName }
 function CollapseAndTruncate(CONST s: string; MaxChars: Integer): string;    { One line, cut at the end: 'First words of a long te...'. For a label made of free text }


IMPLEMENTATION

USES LightCore, LightCore.StrBuilder;

{-----------------------------------------------------------------------------------------------------------------------
   ForcedWrapString
   This is used to break DNA (Fasta files) string in pieces
------------------------------------------------------------------------------------------------------------------------

  Also exists:
    System.SysUtils.WrapText (282ms vs 31ms my ForcedWrapString function).
    It will nicely (like in a Word doc) wrap the text.
    This means that some lines will be shorter than MaxRowLenght intentionally in order to keep the words unbreaked.
    It wraps the text also when it encounters a separator char (like space, tab).
    If the separator is not encountered, the text is never wrapped !!!
    So, it is great for splitting actual text (like in books) but not for DNA strings.

  ----------

  Speed test: 500x loop; test file: TesterForm.pas 2.7K ; wrap after 20 chars

    484ms    SysUtils.WrapText - unbuffered
    5788ms   WrapString        - unbuffered (Result:= Result+ s[i])
    31ms     WrapString        - buffered (cmStrBuilder)
-----------------------------------------------------------------------------------------------------------------------}

{ Wraps a string by inserting line breaks at fixed intervals.
  Unlike System.SysUtils.WrapText, this forces breaks regardless of word boundaries.
  Useful for DNA sequences, fixed-width data, etc. }
function WrapStringForced(const s: string; MaxRowLength: Integer): string;
var
   BufferSize, i, Row: Integer;
   StrBuilder: LightCore.StrBuilder.TCStringBuilder;
begin
  Row:= 0;
  Result:= '';
  BufferSize:= Length(s);
  BufferSize:= BufferSize + Round(BufferSize * 0.02);  { Add 2% buffer for line breaks }
  StrBuilder:= TCStringBuilder.Create(BufferSize);
  try
    for i:= 1 to Length(s) do
    begin
      Inc(Row);
      StrBuilder.AddChar(s[i]);
      if Row >= MaxRowLength then
      begin
        StrBuilder.AddEnter;
        Row:= 0;
      end;
    end;
    Result:= StrBuilder.AsText;
  finally
    FreeAndNil(StrBuilder);
  end;
end;



function WrapStringForcedA(CONST s: AnsiString; MaxRowLength: integer): AnsiString;    { Also exists: System.SysUtils.WrapText }
begin
 Result:= ansistring(WrapStringForced(string(s), MaxRowLength));
end;


{ Truncates s to whole words. The result never exceeds MaxChars.
  Every whole word that fits is kept: ('Hello World Test', 11) gives 'Hello World'.
  A cut inside a word ends after the last space, tab, line break or hyphen before it, and that separator stays: ('Hello World Test', 13) gives 'Hello World '.
  No separator within MaxChars: hard cut at MaxChars.
  Line breaks inside the kept text stay unchanged. }
function TruncateToWord(const s: string; MaxChars: Integer): string;
CONST
  WhiteSpace = [' ', #9, #13, #10];
  WordBreak  = [' ', #9, #13, #10, '-'];
var
  i: Integer;
begin
  if MaxChars < 1 then EXIT('');
  if Length(s) <= MaxChars then EXIT(s);

  { The character right after the cut is white space, so the cut falls between two words }
  if CharInSet(s[MaxChars + 1], WhiteSpace) then
    if (s[MaxChars] = #13) AND (s[MaxChars + 1] = #10)
    then EXIT(Copy(s, 1, MaxChars - 1))     { The cut falls inside a CRLF pair: drop its CR too }
    else EXIT(Copy(s, 1, MaxChars));

  { The cut falls inside a word: end after the last separator before it }
  for i:= MaxChars downto 1 do
    if CharInSet(s[i], WordBreak)
    then EXIT(Copy(s, 1, i));

  { No separator within MaxChars }
  Result:= Copy(s, 1, MaxChars);
end;


{ Only shows the start and the end of the text, with '..' between them. The result is never longer than MaxLength.
  A text that already fits is returned unchanged.
  MaxLength below 4 leaves no room for one character on each side of the '..': the first MaxLength characters are
  kept (none if MaxLength <= 0).
  Works with UNC paths. }
function ShortenString(CONST s: string; MaxLength: Integer): string;
VAR TotalLength, FLength: Integer;
begin
  TotalLength:= Length(s);
  if TotalLength <= MaxLength
  then EXIT(s);
  if MaxLength < 4
  then EXIT(System.Copy(s, 1, MaxLength));

  FLength:= (MaxLength div 2) - 2;
  Result := System.Copy(s, 1, FLength)
          + '..'
          + System.Copy(s, TotalLength-FLength, TotalLength);
end;


{ Makes any text fit for one line of a list or a grid cell.
  First every run of spaces, tabs and line breaks becomes one space, and the ones at the start and at the end are
  dropped. Then, if more than MaxChars characters are left, the text is cut after MaxChars characters and '...' is
  added, so the result is at most MaxChars + 3 long.
  The cut never falls between the two halves of a surrogate pair: the whole pair is dropped. }
function CollapseAndTruncate(CONST s: string; MaxChars: Integer): string;
VAR
  i, Cut: Integer;
  Ch: Char;
  InGap: Boolean;
  SB: TStringBuilder;
begin
  SB:= TStringBuilder.Create(Length(s));
  TRY
    InGap:= FALSE;
    for i:= 1 to Length(s) do
      begin
        Ch:= s[i];
        if CharInSet(Ch, [' ', #9, #10, #13])
        then InGap:= TRUE
        else
          begin
            if InGap AND (SB.Length > 0)
            then SB.Append(' ');
            InGap:= FALSE;
            SB.Append(Ch);
          end;
      end;
    Result:= SB.ToString;
  FINALLY
    FreeAndNil(SB);
  END;

  if Length(Result) <= MaxChars
  then EXIT;
  if MaxChars < 1
  then EXIT('...');

  Cut:= MaxChars;
  if (Result[Cut] >= #$D800) AND (Result[Cut] <= #$DBFF)   { A high surrogate: its low half is the next character }
  then Dec(Cut);
  Result:= Copy(Result, 1, Cut) + '...';
end;





















{ Merges ALL lines into a single block of text by removing line breaks.
  Replaces CRLF with nothing and TAB with space.
  Note: Performance warning - slow for large files (75s for 1.87MB). }
function UnWrapString(const s: string): string;
begin
  Result:= StringReplace(s,      CRLF, '',  [rfReplaceAll]);
  Result:= StringReplace(Result, Tab,  ' ', [rfReplaceAll]);
end;


{ Restores text that has been formatted with broken lines (e.g., different page layouts).

  Parameters:
    Separators - Characters that indicate intentional line breaks. Use #tab for tab, #enter for enter.
    RemoveExtraEnters - Collapses multiple consecutive empty lines into one.
    AddExtraSpace - Adds a space where lines are joined. }
function UnwrapText(s: string; Separators: string; RemoveExtraEnters, AddExtraSpace: Boolean): string;
var
  x: Integer;
  IsSepa: Boolean;
  SeparatorSet: TSysCharSet;

  function PreviousCharIsSeparator: Boolean;
  begin
    Result:= CharInSet(s[x-1], SeparatorSet);
  end;

begin
  { Handle short strings }
  if Length(s) < 3 then
  begin
    Result:= s;
    EXIT;
  end;

  { Remove extra enters }
  if RemoveExtraEnters then
  begin
    s:= StringReplace(s, CRLF+CRLF+CRLF+CRLF, CRLF+CRLF, [rfReplaceAll]);
    s:= StringReplace(s, CRLF+CRLF+CRLF,      CRLF+CRLF, [rfReplaceAll]);
  end;

  { Remove multiple consecutive spaces }
  s:= StringReplace(s, '    ', ' ', [rfReplaceAll]);

  { Build separator set from string }
  Separators:= StringReplace(Separators, '#tab',   Tab,  [rfReplaceAll, rfIgnoreCase]);
  Separators:= StringReplace(Separators, '#enter', CRLF, [rfReplaceAll, rfIgnoreCase]);
  SeparatorSet:= [];
  for x:= 1 to Length(Separators) do
    SeparatorSet:= SeparatorSet + [Separators[x]];

  { Process the string.
    It starts at character 1, so a line of one character is unwrapped too. s is never empty here: the
    replacements above shorten it (4 spaces to 1), but none of them can remove its last character. }
  x:= 1;
  Result:= '';
  repeat
    if (s[x] = #13) AND (x < Length(s)) AND (s[x+1] = #10) then
    begin
      IsSepa:= (x = 1) OR PreviousCharIsSeparator;   { x = 1: a break at the start of the text has no line before it to join, so it is kept }
      if IsSepa then
      begin
        { Keep the line break (it follows a separator like period) }
        Result:= Result + CRLF;
        Inc(x, 2);
      end
      else
      begin
        { Remove the line break (unwrap the text) }
        Inc(x, 2);
        if AddExtraSpace
        then Result:= Result + ' ';
      end
    end
    else
    begin
      Result:= Result + s[x];
      Inc(x);
    end;
  until x > Length(s);   { > (not >=): with >= the loop stopped one char early and the LAST character of any text not ending in a line break was silently dropped (fixed 2026.07) }
end;


end.
