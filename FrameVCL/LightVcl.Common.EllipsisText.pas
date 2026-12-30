UNIT LightVcl.Common.EllipsisText;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
==============================================================================================================

   Shortens a text so it can fix in the specified canvas.
   Example: 'This is a long text that will be truncated' could be shortened to something like "This is a...runcated'.

   Also exists:
        FileCtrl.MinimizeName (if you require pixels)
        cGraphics.DrawStringEllipsis
        LightCore.WrapString.ShortenString
        LightCore.WrapString.CollapseAndTruncate
        LightCore.IO.ShortenFileName

   TESTER:
       LightSaber\Demo\VCL\Demo cGraphText.pas\VCL_Demo_cGraphText.dpr

=============================================================================================================}

INTERFACE

USES
   Winapi.Windows, System.Types, System.SysUtils, System.AnsiStrings, Vcl.Graphics, Vcl.StdCtrls;

function GetAverageCharSize(Canvas: TCanvas): TPoint;

{ Pure text routines }
function  ShortenString      (CONST s: String; MaxLength: Integer): String;  { Replace long text with ellipsis. Also exists: FileCtrl.MinimizeName }

{ Graphics routines }
function  DrawStringEllipsis (CONST s: string; Canvas: TCanvas; ARect: TRect): integer;  overload;
function  DrawStringEllipsis (CONST s: string; Canvas: TCanvas): integer; overload;

function  GetEllipsisText    (CONST s: String; Canvas: TCanvas; MaxWidth, MaxHeight: Integer; Font: TFont = nil; PathEllipsis: Boolean = False; TextFormat: TTextFormat = []): String; overload;
function  GetEllipsisText    (CONST s: String; Handle: HDC;     MaxWidth, MaxHeight: Integer;                    PathEllipsis: Boolean = False; TextFormat: LongWord = 0): string; overload;
function  GetEllipsisText    (CONST s: string; Canvas: TCanvas; MaxWidth: Integer): string; overload;

{ Shows Head + Tail in one line. Where that is too wide for the label, Head is cut and ends with '...', and Tail stays whole: 'My long file na..., 23 min'
  The label keeps its width, so its AutoSize must be FALSE. It must have a parent, because it measures the text on its own canvas. }
procedure FitCaption         (ALabel: TLabel; Head: string; CONST Tail: string = '');


IMPLEMENTATION

USES
   LightCore.WrapString;


{--------------------------------------------------------------------------------------------------
   GET STRING BASED ON CANVAS SIZE
--------------------------------------------------------------------------------------------------}

// Source: www.delphipraxis.net/164139-text-kuerzen-ellipsis.html
function GetEllipsisText(CONST S: String; Canvas: TCanvas; MaxWidth, MaxHeight: Integer; Font: TFont = nil; PathEllipsis: Boolean = False; TextFormat: TTextFormat = []): String;
var
  R: TRect;
  TempCanvas: TCanvas;
  ScratchBmp: TBitmap;
begin
  ScratchBmp:= nil;

  Result := S;

  // Use our own canvas if "Canvas" was nil.
  // Note: a raw TCanvas.Create has NO handle (base TCanvas.CreateHandle is a no-op), so TextRect on it
  // raises EInvalidOperation 'Canvas does not allow drawing'. A scratch TBitmap provides a valid memory DC.
  if Assigned(Canvas)
  then TempCanvas := Canvas
  else
    begin
      ScratchBmp:= TBitmap.Create;
      TempCanvas:= ScratchBmp.Canvas;
    end;
  try
    if Assigned(Font)
    then TempCanvas.Font.Assign(Font);

    // Text format
    TextFormat := TextFormat + [tfCalcRect, tfModifyString];
    if PathEllipsis
    then TextFormat := TextFormat + [tfPathEllipsis];
    if TextFormat * [tfEndEllipsis, tfPathEllipsis] = []
    then TextFormat := TextFormat + [tfEndEllipsis];

    // Draw
    R := Rect(1, 1, MaxWidth, MaxHeight);
    TempCanvas.TextRect(R, Result, TextFormat);
  finally
    FreeAndNil(ScratchBmp);  // Scratch bitmap (and its canvas) was created ONLY if Canvas was nil
  end;
end;



{ The same for a device context instead of a canvas. The text is measured with the font selected in Handle.
  Tests: TestGetEllipsisText_Handle_* in UnitTesting\Test.LightVcl.Common.EllipsisText.pas }
function GetEllipsisText(CONST S: String; Handle: HDC; MaxWidth, MaxHeight: Integer; PathEllipsis: Boolean = False; TextFormat: LongWord = 0): String;
var
  R: TRect;
begin
  { DT_MODIFYSTRING may add up to 4 characters to the buffer (MSDN, DrawText) - without this slack
    DrawTextEx could write past the end of the string's heap block. The #0 padding also guarantees
    that the final StrLen trim stops right after the original text when DrawTextEx does not modify it. }
  Result := S + #0#0#0#0;

  TextFormat := TextFormat or DT_CALCRECT or DT_MODIFYSTRING;
  if PathEllipsis
  then TextFormat := TextFormat or DT_PATH_ELLIPSIS;
  if TextFormat and (DT_END_ELLIPSIS or DT_PATH_ELLIPSIS) = 0
  then TextFormat := TextFormat or DT_END_ELLIPSIS;

  R := Rect(1, 1, MaxWidth, MaxHeight);
  DrawTextEx(Handle, PChar(Result), Length(S), R, TextFormat, nil);
  SetLength(Result, StrLen(PChar(Result)));
end;



{ Takes a long string and truncates it in the middle. Example: '123...789'
  The cut text is at most MaxWidth pixels wide, except when not even '...' fits: then the result is '...' }
function GetEllipsisText(CONST s: string; Canvas: TCanvas; MaxWidth: Integer): string;
var
  NewStr, LastStr: string;
  TextSize: TSize;
begin
  NewStr := '...';

  GetTextExtentPoint32(Canvas.Handle, s, Length(s), TextSize);
  if TextSize.cX > MaxWidth
  then
   begin
     //Start with the smallest possible truncated-and-ellipsis-modified string, and expand until we have the biggest one that can fit
     for VAR i:= 1 to Length(s) div 2 do
      begin
         LastStr := NewStr;
         NewStr := Copy(s, 1, I) + '...' + Copy(s, Length(s) - I + 1, I);   // Get the first I chars, then the ellipsis, then the last I chars
         GetTextExtentPoint32(Canvas.Handle, NewStr, Length(NewStr), TextSize);
         if TextSize.cx > MaxWidth                                          // NewStr already holds the ellipsis
         then Exit(LastStr);
      end;
     Result:= NewStr;   // Only the middle character was left out (odd length), or the text has a single character
   end
  else
     Result:= s;   //The string will fit in the width of the given rect, don't mess with it
end;


procedure FitCaption(ALabel: TLabel; Head: string; CONST Tail: string = '');
VAR Fitted: string;
begin
  Fitted:= Head + Tail;
  ALabel.Canvas.Font:= ALabel.Font;
  while (Head <> '') AND (ALabel.Canvas.TextWidth(Fitted) > ALabel.Width) do
   begin
    SetLength(Head, Length(Head) - 1);
    if (Head <> '') AND (Head[Length(Head)] >= #$D800) AND (Head[Length(Head)] <= #$DBFF)    { The first half of a character that needs two, such as an emoji }
    then SetLength(Head, Length(Head) - 1);
    Fitted:= TrimRight(Head) + '...' + Tail;
   end;
  ALabel.Caption:= Fitted;
end;









function DrawStringEllipsis(CONST s: string; Canvas: TCanvas; aRect: TRect): integer;
var
  Buf: array of Char;
begin
  // DrawText with DT_MODIFYSTRING modifies the buffer in-place, and may add up to 4 characters (MSDN, DrawText).
  SetLength(Buf, Length(s) + 5);        // +1 for null terminator
  StrPLCopy(PChar(Buf), s, Length(s));  // Writes a terminating #0

  // cchText is the LENGTH OF THE STRING, not the buffer capacity (MSDN, DrawText). Passing the capacity made
  // DrawText render the trailing #0 fillers as real characters (.notdef boxes in some fonts) and feed
  // them into the ellipsis-fitting logic. The extra buffer space is still required for DT_MODIFYSTRING.
  Result:= DrawText(Canvas.Handle, PChar(Buf), Length(s), aRect,
                    DT_LEFT or DT_END_ELLIPSIS or DT_MODIFYSTRING {or DT_CALCRECT});
end;


function DrawStringEllipsis(CONST s: string; Canvas: TCanvas): integer;
begin
  Result:= DrawStringEllipsis(s, Canvas, Canvas.ClipRect);
end;








{--------------------------------------------------------------------------------------------------
   PURE TEXT ROUTINES
--------------------------------------------------------------------------------------------------}

{ Only show the start and the end of the text with ellipses in-between.
  Note: For all Unicode lovers, you can keep two more original characters by using the ellipsis character (U+2026: HORIZONTAL ELLIPSIS)
  Works with UNC paths }
{==============================================================================================================
   TO BE DELETED
   The routine lives in LightCore.WrapString (it needs no VCL). This one-line call keeps old callers compiling.
==============================================================================================================}
function ShortenString(CONST s: String; MaxLength: Integer): string;
begin
  Result:= LightCore.WrapString.ShortenString(s, MaxLength);
end;











{ Average text-size on specified canvas. Function copied from Vcl.Dialogs.PAS because it is not exposed there in "Interface" }
function GetAverageCharSize(Canvas: TCanvas): TPoint;
var
  I: Integer;
  Buffer: array[0..51] of Char;
begin
  for I := 0 to 25 do Buffer[I] := Chr(I + Ord('A'));
  for I := 0 to 25 do Buffer[I + 26] := Chr(I + Ord('a'));
  GetTextExtentPoint(Canvas.Handle, Buffer, 52, TSize(Result));
  Result.X := Result.X div 52;
end;


end.
