UNIT LightVcl.Visual.MinimalPathLabel;

{=============================================================================================================
   2026.01
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  TMinimalPathLabel - A TLabel descendant that truncates the middle of file paths when they don't fit.

  When displaying a path, truncates the middle of the text if the entire path cannot fit into the
  visible area of the control. Uses Vcl.FileCtrl.MinimizeName internally.

  IMPORTANT: This component ONLY works with filenames and paths because MinimizeName is path-aware!
  For general text ellipsis, use LightVcl.Common.EllipsisText instead.

  If ShowFullTextAsHint is TRUE then the entire untruncated path will be shown in the Hint.
  A hint of your own (written in the DFM or in code) is kept: the full path is shown on the line below it.

  Usage:
    MinimalPathLabel1.CaptionMin:= 'C:\Very\Long\Path\To\Some\File.txt';

--------------------------------------------------------------------------------------------------}

INTERFACE
{.$D-}    { 'NoDebugInfo' switch  }
{.$WARN UNIT_PLATFORM OFF}   {Silence the 'W1005 Unit Vcl.FileCtrl is specific to a platform' warning }

USES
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
   public
    constructor Create(AOwner: TComponent); override;
    procedure Resize; override;
   published
    property CaptionMin: string read FFullCaption write SetCaption;
    property ShowFullTextAsHint: Boolean read FShowFull write FShowFull default TRUE;
  end;

procedure Register;

IMPLEMENTATION
{$WARN GARBAGE OFF}                                                                                {Silence the: 'W1011 Text after final END' warning }







constructor TMinimalPathLabel.Create(AOwner: TComponent);
begin
 inherited Create(AOwner);                                                                         // Note: Don't set 'Parent:= Owner' in constructor. Details: http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create
 ShowHint:= TRUE;
 FShowFull:= TRUE;
 FFullCaption:= 'Minimized text';
end;


{ Updates the minimized caption based on the current width.
  Called internally after Width changes or when CaptionMin is set. }
procedure TMinimalPathLabel.UpdateMinimizedCaption;
begin
 { Parent must be tested BEFORE Canvas is touched. A label with no parent window cannot create its
   canvas - TControlCanvas.CreateHandle raises EInvalidOperation, 'Control has no parent window' -
   so setting CaptionMin before the control was parented used to crash. Show the full text until
   then; Resize runs this again as soon as the control has a parent and a width. }
 if (Width > 0) AND (Parent <> NIL)
 then Caption:= Vcl.FileCtrl.MinimizeName(FFullCaption, Canvas, Width)
 else Caption:= FFullCaption;  // Fallback when control not yet sized or not yet parented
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
