UNIT LightCore.ColorList;

{=============================================================================================================
   2026.12.30
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
   TColorList - the colours of a program, each with a name, and a text file in which the user changes them.
   It knows no VCL, no FMX and no file: the program loads and saves the text.
   Tests: UnitTesting\Test.LightCore.ColorList.pas

   How to use it:
     Add each colour with its default, then call Read with the text of the file.
     No file yet: save FileText. Every colour line in it starts with ";", so it is switched off.
     Why switched off: a live line would keep the old default for ever, also after an update of the program changes it.

   The file:
     Name = #RRGGBB   ; comment
     #AARRGGBB is allowed only for a colour that can be transparent: 00 is invisible, FF is solid.
     A line that starts with ";" or "[" is skipped. Upper and lower case of a name count as equal.

   A mistake never raises: the line is skipped and Problems gets one text. The program decides where to show the texts.
     - not "Name = #RRGGBB"           one problem per line
     - a name that is not in the list one problem per line
     - the same name twice            one problem per line, the last one counts
     - names that the file does not hold at all, not even switched off: one problem for all of them together,
       because the file is then from an older version of the program
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.UITypes;

TYPE
  TNamedColor = record
    Group  : string;                 { Only for the file: the heading above the colour }
    Name   : string;
    Comment: string;
    Default: TAlphaColor;
    Value  : TAlphaColor;
    CanBeTransparent: Boolean;
    function Changed: Boolean;       { By the user }
  end;

  TColorList = class
  private
    FItems   : TArray<TNamedColor>;
    FProblems: TArray<string>;
    function  getItem(Index: Integer): TNamedColor;
    procedure addProblem(CONST Text: string);
    function  isSwitchedOff(CONST Line: string): Integer;
  public
    { Colours of one group come one after the other }
    procedure Add(CONST Group, Name: string; Default: TAlphaColor; CONST Comment: string; CanBeTransparent: Boolean = FALSE);
    procedure Read(CONST Text: string);                     { First sets every colour back to its default }
    function  FileText(CONST Head: string): string;         { Head: lines above the colours. Each gets a ";" in front }
    function  IndexOf(CONST Name: string): Integer;         { -1 = not in the list }
    function  AnyChanged: Boolean;
    property  Items[Index: Integer]: TNamedColor read getItem; default;     { In the order of Add }
    property  Problems: TArray<string> read FProblems;
  end;

{ Strict: "#", then exactly 6 hex digits, or 8 with AllowAlpha. FALSE = something else, and Color is then 0 }
function TryHexToAlphaColor(CONST Text: string; AllowAlpha: Boolean; OUT Color: TAlphaColor): Boolean;

{ #RRGGBB, or #AARRGGBB with WithAlpha }
function AlphaColorToHex(Color: TAlphaColor; WithAlpha: Boolean = FALSE): string;

{ A TColor of the VCL ($00BBGGRR). The transparency is lost }
function AlphaColorToBgr(Color: TAlphaColor): TColor;


IMPLEMENTATION


function TryHexToAlphaColor(CONST Text: string; AllowAlpha: Boolean; OUT Color: TAlphaColor): Boolean;
VAR
  i: Integer;
  Number: Cardinal;
begin
  Color := 0;
  Result:= (Length(Text) = 7) OR (AllowAlpha AND (Length(Text) = 9));
  if NOT Result OR (Text[1] <> '#') then EXIT(FALSE);
  Number:= 0;
  for i:= 2 to Length(Text) do
    case Text[i] of
      '0'..'9': Number:= (Number SHL 4) OR Cardinal(Ord(Text[i]) - Ord('0'));
      'A'..'F': Number:= (Number SHL 4) OR Cardinal(Ord(Text[i]) - Ord('A') + 10);
      'a'..'f': Number:= (Number SHL 4) OR Cardinal(Ord(Text[i]) - Ord('a') + 10);
      else EXIT(FALSE);
    end;
  if Length(Text) = 7
  then Number:= Number OR $FF000000;
  Color:= Number;
end;


function AlphaColorToHex(Color: TAlphaColor; WithAlpha: Boolean = FALSE): string;
begin
  if WithAlpha
  then Result:= '#' + IntToHex(Cardinal(Color), 8)
  else Result:= '#' + IntToHex(Cardinal(Color) AND $FFFFFF, 6);
end;


function AlphaColorToBgr(Color: TAlphaColor): TColor;
begin
  Result:= TColor(((Color AND $FF) SHL 16) OR (Color AND $FF00) OR ((Color SHR 16) AND $FF));
end;


function TNamedColor.Changed: Boolean;
begin
  Result:= Value <> Default;
end;


{-------------------------------------------------------------------------------------------------------------
   TColorList
-------------------------------------------------------------------------------------------------------------}
function TColorList.getItem(Index: Integer): TNamedColor;
begin
  Result:= FItems[Index];
end;


function TColorList.IndexOf(CONST Name: string): Integer;
VAR i: Integer;
begin
  for i:= 0 to High(FItems) do
    if SameText(FItems[i].Name, Name) then EXIT(i);
  Result:= -1;
end;


function TColorList.AnyChanged: Boolean;
VAR Item: TNamedColor;
begin
  for Item in FItems do
    if Item.Changed then EXIT(TRUE);
  Result:= FALSE;
end;


procedure TColorList.addProblem(CONST Text: string);
begin
  FProblems:= FProblems + [Text];
end;


procedure TColorList.Add(CONST Group, Name: string; Default: TAlphaColor; CONST Comment: string; CanBeTransparent: Boolean = FALSE);
VAR Item: TNamedColor;
begin
  Assert(IndexOf(Name) < 0, 'The colour ' + Name + ' is in the list already');
  Item.Group  := Group;
  Item.Name   := Name;
  Item.Comment:= Comment;
  Item.Default:= Default;
  Item.Value  := Default;
  Item.CanBeTransparent:= CanBeTransparent;
  FItems:= FItems + [Item];
end;


{ The colour whose line is switched off here; -1 = a normal comment }
function TColorList.isSwitchedOff(CONST Line: string): Integer;
VAR
  Text: string;
  EqualPos: Integer;
begin
  Text    := Line.TrimLeft([';', ' ', #9]);
  EqualPos:= Pos('=', Text);
  if EqualPos = 0
  then Result:= -1
  else Result:= IndexOf(Trim(Copy(Text, 1, EqualPos - 1)));
end;


procedure TColorList.Read(CONST Text: string);
VAR
  Lines, New: TArray<string>;
  Line, Value, Place: string;
  Seen, IsSet: TArray<Boolean>;
  Color: TAlphaColor;
  i, k, EqualPos: Integer;
begin
  FProblems:= NIL;
  for i:= 0 to High(FItems) do
    FItems[i].Value:= FItems[i].Default;
  SetLength(Seen,  Length(FItems));
  SetLength(IsSet, Length(FItems));

  Lines:= Text.Replace(#13#10, #10).Replace(#13, #10).Split([#10]);
  for i:= 0 to High(Lines) do
   begin
    Line:= Trim(Lines[i]);
    if (Line = '') OR (Line[1] = '[') then CONTINUE;
    if Line[1] = ';' then
     begin
      k:= isSwitchedOff(Line);
      if k >= 0 then Seen[k]:= TRUE;
      CONTINUE;
     end;

    Place   := 'Line ' + IntToStr(i + 1) + ' (' + Copy(Line, 1, 80) + '): ';
    EqualPos:= Pos('=', Line);
    if EqualPos = 0 then
     begin
      addProblem(Place + 'it must be: Name = #RRGGBB');
      CONTINUE;
     end;
    k:= IndexOf(Trim(Copy(Line, 1, EqualPos - 1)));
    if k < 0 then
     begin
      addProblem(Place + 'there is no colour with this name');
      CONTINUE;
     end;
    Seen[k]:= TRUE;

    Value:= Copy(Line, EqualPos + 1, MaxInt);
    if Pos(';', Value) > 0
    then Value:= Copy(Value, 1, Pos(';', Value) - 1);
    if NOT TryHexToAlphaColor(Trim(Value), FItems[k].CanBeTransparent, Color) then
     begin
      if FItems[k].CanBeTransparent
      then addProblem(Place + 'the colour must be # and 6 or 8 digits from 0 to F')
      else addProblem(Place + 'the colour must be # and 6 digits from 0 to F');
      CONTINUE;
     end;
    if IsSet[k]
    then addProblem(Place + 'this name stands twice, the last one counts');
    IsSet[k]:= TRUE;
    FItems[k].Value:= Color;
   end;

  New:= NIL;
  for i:= 0 to High(FItems) do
    if NOT Seen[i]
    then New:= New + [FItems[i].Name];
  if New <> NIL
  then addProblem('The file does not hold these colours: ' + string.Join(', ', New) + '. Delete the file to get a new one with all colours.');
end;


function TColorList.FileText(CONST Head: string): string;
CONST COMMENT_COLUMN = 48;
VAR
  Lines: TStringBuilder;
  Item: TNamedColor;
  Line, Group: string;
begin
  Lines:= TStringBuilder.Create;
  TRY
    for Line in Head.Replace(#13#10, #10).Split([#10]) do
      Lines.Append(TrimRight('; ' + Line)).AppendLine;
    Group:= '';
    for Item in FItems do
     begin
      if Item.Group <> Group then
       begin
        Group:= Item.Group;
        Lines.AppendLine.AppendLine.Append('[' + Group + ']').AppendLine;
       end;
      Line:= ';' + Item.Name + ' = ' + AlphaColorToHex(Item.Default, Item.CanBeTransparent);
      if Item.Comment <> ''
      then Line:= Line.PadRight(COMMENT_COLUMN) + ' ; ' + Item.Comment;
      Lines.Append(Line).AppendLine;
     end;
    Result:= Lines.ToString;
  FINALLY
    FreeAndNil(Lines);
  END;
end;


end.
