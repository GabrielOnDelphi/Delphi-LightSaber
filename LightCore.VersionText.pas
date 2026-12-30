UNIT LightCore.VersionText;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Reads and compares version numbers that stand in a text: '3.8.0.0', '1.16+beta.1'.
   A version is one or more numbers with dots between them, at the start of the text. The first other character ends it.

   Example:
      if VersionBelow(InstalledVersion, '1.17')
      then AppDataCore.LogWarn('Please update');

   The version of an EXE file: LightCore.ExeVersion.pas
   Tester: c:\Projects\LightSaber\UnitTesting\Test.LightCore.VersionText.pas
=============================================================================================================}

INTERFACE

USES
   System.SysUtils;


{ '3.8.0.0' -> [3,8,0,0]; '1.16+beta.1' -> [1,16]. FALSE when the text does not start with a digit ('v2'), or when a number is too large }
function TryParseVersion(CONST Text: string; OUT Parts: TArray<Integer>): Boolean;

{ Below 0, 0 or above 0. A missing part counts as 0, so '3.1.2' = '3.1.2.0' }
function CompareVersionParts(CONST A, B: TArray<Integer>): Integer;

{ TRUE only when both texts are versions and Version is lower than Minimum. An empty Minimum gives FALSE }
function VersionBelow(CONST Version, Minimum: string): Boolean;

{ '3.8.0.0' -> '3.8.0'. Every other text comes back as it is, also '3.8.0.5' }
function ShortVersion(CONST Version: string): string;


IMPLEMENTATION


function TryParseVersion(CONST Text: string; OUT Parts: TArray<Integer>): Boolean;
VAR
  i, Number: Integer;
  InNumber: Boolean;
begin
  Parts:= NIL;
  Number:= 0;
  InNumber:= FALSE;

  for i:= 1 to Length(Text) do
    if CharInSet(Text[i], ['0'..'9']) then
      begin
        if Number > 99999999 then EXIT(FALSE);      { One more digit could overflow }
        Number:= Number * 10 + Ord(Text[i]) - Ord('0');
        InNumber:= TRUE;
      end
    else
      if (Text[i] = '.') AND InNumber then
        begin
          Parts:= Parts + [Number];
          Number:= 0;
          InNumber:= FALSE;
        end
      else
        Break;                                      { '+beta.1', ' (test)' }

  if InNumber then Parts:= Parts + [Number];
  Result:= Length(Parts) > 0;
end;


function CompareVersionParts(CONST A, B: TArray<Integer>): Integer;
VAR
  i, PartA, PartB, Count: Integer;
begin
  Count:= Length(A);
  if Length(B) > Count then Count:= Length(B);

  for i:= 0 to Count - 1 do
    begin
      if i < Length(A) then PartA:= A[i] else PartA:= 0;
      if i < Length(B) then PartB:= B[i] else PartB:= 0;
      if PartA <> PartB then EXIT(PartA - PartB);
    end;
  Result:= 0;
end;


function VersionBelow(CONST Version, Minimum: string): Boolean;
VAR
  V, M: TArray<Integer>;
begin
  if NOT TryParseVersion(Version, V) then EXIT(FALSE);
  if NOT TryParseVersion(Minimum, M) then EXIT(FALSE);
  Result:= CompareVersionParts(V, M) < 0;
end;


function ShortVersion(CONST Version: string): string;
VAR
  Parts: TArray<Integer>;
  Three: string;
begin
  if NOT TryParseVersion(Version, Parts) OR (Length(Parts) <> 4) OR (Parts[3] <> 0)
  then EXIT(Version);

  Three:= IntToStr(Parts[0]) + '.' + IntToStr(Parts[1]) + '.' + IntToStr(Parts[2]);
  if Version = Three + '.0'
  then Result:= Three                               { Only a pure '3.8.0.0': '3.8.0.0+x' keeps its suffix }
  else Result:= Version;
end;


end.
