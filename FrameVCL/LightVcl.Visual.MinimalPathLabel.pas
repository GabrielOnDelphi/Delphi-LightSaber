UNIT LightVcl.Visual.MinimalPathLabel;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  TMinimalPathLabel - A TLabel descendant that truncates the middle of file paths when they don't fit.

  When displaying a path, truncates the middle of the text if the entire path cannot fit into the
  visible area of the control. Uses Vcl.FileCtrl.MinimizeName internally.

  IMPORTANT: This component ONLY works with filenames and paths because MinimizeName is path-aware!
  For general text ellipsis, use LightVcl.Common.EllipsisText instead.

  If ShowFullTextAsHint is TRUE then the entire untruncated path will be shown in the Hint.
  A hint of your own (written in the DFM or in code) is kept: the full path is shown on the line below it.

  AutoSize is FALSE by default: with TRUE the label shrinks to a short path, and the next, longer path is then cut to that width.

  Usage:
    MinimalPathLabel1.CaptionMin:= 'C:\Very\Long\Path\To\Some\File.txt';

--------------------------------------------------------------------------------------------------}

INTERFACE
{.$D-}    { 'NoDebugInfo' switch  }
{.$WARN UNIT_PLATFORM OFF}   {Silence the 'W1005 Unit Vcl.FileCtrl is specific to a platform' warning }

USES
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, Vcl.Controls, Vcl.StdCtrls, Vcl.FileCtrl;

TYPE
  TMinimalPathLabel = class(TLabel)
   private
    FFullCaption: string;
    FShowFull: Boolean;
    FUserHint: string;   { The hint of the user (DFM or code), shown above the full path }
    FAutoHint: string;   { The last hint that SetCaption wrote. A Hint different from it was set by the user }
    procedure SetCaption(Value: string);
    procedure UpdateMinimizedCaption;
    function  minimizedCaption: string;
    procedure CMFontChanged(var Message: TMessage); message CM_FONTCHANGED;
   protected
    procedure Loaded; override;
   public
    constructor Create(AOwner: TComponent); override;
    procedure Resize; override;
   published
    property CaptionMin: string read FFullCaption write SetCaption;
    property ShowFullTextAsHint: Boolean read FShowFull write FShowFull default TRUE;
    property AutoSize default FALSE;        { Same here }
    property ShowAccelChar default FALSE;   { The constructor sets it, so the default must match it }
  end;

procedure Register;

IMPLEMENTATION
{$WARN GARBAGE OFF}                                                                                {Silence the: 'W1011 Text after final END' warning }







constructor TMinimalPathLabel.Create(AOwner: TComponent);
begin
 inherited Create(AOwner);                                                                         // Note: Don't set 'Parent:= Owner' in constructor. Details: http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create
 AutoSize:= FALSE;
 ShowHint:= TRUE;
 FShowFull:= TRUE;
 ShowAccelChar:= FALSE;                                                                            // '&' is a legal character in a file name. With TRUE, 'R&D' is painted as 'RD'
end;


procedure TMinimalPathLabel.Loaded;
begin
 inherited Loaded;
 UpdateMinimizedCaption;    { The form scales its controls between the reading of CaptionMin and this moment, and no Resize runs while csLoading is set }
end;


{ The text that fits into the current width.
  Measured on the desktop DC, as TCustomLabel.AdjustBounds does: the canvas of the label needs a window of the parent, and a panel that has no parent yet raises EInvalidOperation.
  The canvas takes the font of the label only when TCustomLabel measures or paints the text (DoDrawText), so the font is assigned here. }
function TMinimalPathLabel.minimizedCaption: string;
VAR DC: HDC;
begin
 DC:= GetDC(0);
 TRY
   Canvas.Handle:= DC;
   TRY
     Canvas.Font:= Font;
     Result:= Vcl.FileCtrl.MinimizeName(FFullCaption, Canvas, Width);
   FINALLY
     Canvas.Handle:= 0;
   END;
 FINALLY
   ReleaseDC(0, DC);
 END;
end;


{ Updates the minimized caption based on the current width.
  Called internally after Width or Font changes or when CaptionMin is set. }
procedure TMinimalPathLabel.UpdateMinimizedCaption;
begin
 if (FFullCaption = '') AND (csDesigning in ComponentState) then
  begin
   Caption:= 'Minimized text';     { Only for the form designer. Loaded replaces it at run time }
   EXIT;
  end;

 { Show the full text while the label has no parent or no width. The next Resize or change of the font runs this again }
 if (Width > 0) AND (Parent <> NIL)
 then Caption:= minimizedCaption
 else Caption:= FFullCaption;
end;


{ Another font (also a form that moved to a monitor with another scale) changes the width of the text }
procedure TMinimalPathLabel.CMFontChanged(var Message: TMessage);
begin
 inherited;
 if NOT (csLoading in ComponentState)    { The DFM reads CaptionMin after Font }
 then UpdateMinimizedCaption;
end;


procedure TMinimalPathLabel.SetCaption(Value: string);
begin
 FFullCaption:= Value;
 UpdateMinimizedCaption;
 { Not at design time: the IDE would save the built hint into the DFM, and the next load would show the path twice. }
 if NOT FShowFull OR (csDesigning in ComponentState) then EXIT;

 { The DFM streams Hint before CaptionMin, so a hint of the user is already in place here.
   An older DFM stores Hint = CaptionMin (the IDE saved the hint written at design time): that copy is not a hint of the user. }
 if Hint <> FAutoHint then FUserHint:= Hint;
 if FUserHint = Value then FUserHint:= '';

 if FUserHint = ''
 then FAutoHint:= Value
 else FAutoHint:= FUserHint + sLineBreak + Value;
 Hint:= FAutoHint;
end;


procedure TMinimalPathLabel.Resize;
begin
 inherited;
 UpdateMinimizedCaption;
end;














procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TMinimalPathLabel]);
end;

end.{============================================================================
