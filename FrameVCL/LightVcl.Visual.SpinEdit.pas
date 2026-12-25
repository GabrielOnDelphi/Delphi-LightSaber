UNIT LightVcl.Visual.SpinEdit;

{=============================================================================================================
   2026.01
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  TCubicSpinEdit
      Input validation:
      Checks the value entered by the user. If the value is not in the Min/Max range, the control turns orange and OnChange is NOT called. In the original control, OnChange was called, leading to errors (since the input was invalid/not in range).

  TCubicSpinEditSplit - A SpinEdit with two extra labels
      Sometimes we need to have some text in front or after the SpinEdit (number). For example: Maximum zoom: 20 %. For this we need to manually create three controls: a label, a SpinEdit and then another label and align them all in a TPanel. TCubicSpinEditSplit does it for you. Also, the control will automatically resize to fit the text in it.
      ToDo: If the user deleted the value (not the editor is empty), OnLoseFocus, put the value back in the editor.

  Tester
      c:\Projects\Testers\Cubic VCL SpinEdits\Tester.dpr
=============================================================================================================}

INTERFACE

USES
  Winapi.Messages, System.SysUtils, System.Classes, System.Types, Vcl.Samples.Spin, Vcl.Controls, Vcl.StdCtrls, vcl.Graphics, Vcl.ExtCtrls;


TYPE
 TCubicSpinEdit = class(TSpinEdit)
  private
  public
   procedure Change; override;
 end;

 TCubicSpinEditSplit = class(TPanel)
  private
    FSpin: TCubicSpinEdit;
    FLabelFront: TLabel;
    FLabelEnd: TLabel;
    FAskedHeight: Integer;     { The height that the DFM or the program asked for. The panel is taller while the font of the spin edit needs more }
    FGrowing: Boolean;         { AlignControls makes the panel taller now: not a height that somebody asked for }
    function  getValue: Integer;
    procedure setValue   (const Value: Integer);
    procedure setCaption1(const Value: string);
    procedure setCaption2(const Value: string);
    function  getCaption1: string;
    function  getCaption2: string;
    procedure SetWidth;
  protected
    procedure AlignControls(AControl: TControl; var Rect: TRect); override;
    procedure ChangeScale(M, D: Integer; isDpiChange: Boolean); override;
    procedure CMFontChanged(var Message: TMessage); message CM_FONTCHANGED;
    procedure CreateWnd; override;
    procedure CreateWindowHandle(const Params: TCreateParams); override;
    procedure SetParent(aParent: TWinControl); override;     { SetParent is called during construction AND also during destruction with aParent=nil }
  public
    constructor Create(aOwner: TComponent); override;
    procedure SetBounds(ALeft, ATop, AWidth, AHeight: Integer); override;
  published
    property Spin: TCubicSpinEdit read FSpin;
    property Caption1: string  read getCaption1 write setCaption1;
    property Caption2: string  read getCaption2 write setCaption2;
    property Value   : Integer read getValue    write setValue;
    { The constructor sets these. Their default must match it, else a value equal to the ancestor's default is not written to the DFM }
    property BevelOuter default bvNone;
    property ShowCaption default FALSE;
    property ParentColor default TRUE;
    property AlignWithMargins default TRUE;
 end;


procedure Register;


IMPLEMENTATION

USES Winapi.Windows, LightVcl.Graph.Util, LightCore.Colors;




constructor TCubicSpinEditSplit.Create(aOwner: TComponent);
begin
  inherited Create(aOwner);// Note: Don't set 'Parent:= Owner' in constructor. Details: http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create

  //Width := 134;
  Height:= 22;

  AutoSize    := FALSE;
  BevelOuter  := bvNone;
  ShowCaption := FALSE;
  ParentFont  := TRUE;
  ParentColor := TRUE;
  ParentBackground:= TRUE; // Mandatory
  AlignWithMargins:= TRUE; { Here, not in CreateWindowHandle: that runs after the DFM is read, so it would overwrite the value set in the Object Inspector }

  FLabelFront:= TLabel.Create(Self);
  FLabelFront.Name   := 'LabelFront';
  FLabelFront.Parent := Self; // Here I can set the parent
  FLabelFront.Caption:= 'Front label';  {  Cannot be moved to CreateWnd because if it is there, (when skins are loading) we will override the text set at design time }
  FLabelFront.Layout := tlCenter;
  FLabelFront.Margins.Left := 0;
  FLabelFront.Margins.Right:= 6;
  FLabelFront.AlignWithMargins := TRUE;
  FLabelFront.Align  := alLeft;
  FLabelFront.SetSubComponent(TRUE);

  FSpin:= TCubicSpinEdit.Create(Self);
  FSpin.Name:= 'Spin';
  FSpin.SetSubComponent(TRUE);
  FSpin.Parent:= Self;
  FSpin.Width:= 50;
  FSpin.AlignWithMargins := TRUE;
  FSpin.Margins.Top:= 0;
  FSpin.Margins.Bottom:= 0;
  FSpin.MinValue:= 0;            { Cannot be moved to CreateWnd because if it is there, (when skins are loading) we will override the value set at design time }
  FSpin.MaxValue:= 0;
  FSpin.Align:= alLeft;

  FLabelEnd:= TLabel.Create(Self);
  FLabelEnd.Name:= 'LabelEnd';
  FLabelEnd.Parent := Self;
  FLabelEnd.Caption:= '%';
  FLabelEnd.Layout := tlCenter;
  FLabelEnd.AlignWithMargins := TRUE;
  FLabelEnd.Margins.Top:= 0;
  FLabelEnd.Margins.Bottom:= 0;
  FLabelEnd.Align:= alLeft;
  FLabelEnd.SetSubComponent(TRUE);
end;





procedure TCubicSpinEditSplit.CreateWindowHandle(const Params: TCreateParams);
begin
  inherited;

  { Never FALSE at design time: the IDE itself runs with a VCL style, so VclStylesEnabled is TRUE inside the IDE, and the FALSE was saved into every DFM.
    The ELSE also repairs those DFMs: without it, the saved FALSE paints the panel grey on a white TTabSheet at runtime. }
  if VclStylesEnabled
  AND NOT (csDesigning in ComponentState)
  then ParentBackground:= FALSE  { Without this, the canvas is corrupted when the control is places in a TCubicGroupBox and skins are active. The problem might be with TCubicGroupBox }
  else ParentBackground:= TRUE;
end;


procedure TCubicSpinEditSplit.CreateWnd;
begin
  inherited CreateWnd;
  SetWidth;
end;




function TCubicSpinEditSplit.getValue: Integer;
begin
  Result:= FSpin.Value;
end;

procedure TCubicSpinEditSplit.setValue(const Value: Integer);
begin
  FSpin.Value:= Value;
end;



procedure TCubicSpinEditSplit.setCaption1(const Value: string);
begin
  FLabelFront.Caption:= Value;
  SetWidth;
end;

procedure TCubicSpinEditSplit.setCaption2(const Value: string);
begin
  FLabelEnd.Caption:= Value;
  SetWidth;
end;


function TCubicSpinEditSplit.getCaption1: string;
begin
  Result:= FLabelFront.Caption;
end;

function TCubicSpinEditSplit.getCaption2: string;
begin
  Result:= FLabelEnd.Caption;
end;



procedure TCubicSpinEditSplit.SetWidth;
begin
 if FLabelEnd = NIL then EXIT; // Children not yet created

 VAR NewWidth:= FLabelEnd.Left+ FLabelEnd.Width+ 2;
 if Width <> NewWidth then
   begin
     Width:= NewWidth;

     { Make sure the controls are shown in the correct order }
     FLabelFront.Left:= 0;
     FSpin.Left      := FLabelFront.Left+ FLabelFront.Width+ 1;
     FLabelEnd.Left  := FSpin.Left+ FSpin.Width+ 1;
   end;
end;


// Propagate font changes to children and recalculate width
procedure TCubicSpinEditSplit.CMFontChanged(var Message: TMessage);
begin
  inherited;  { Broadcasts CM_PARENTFONTCHANGED to children that have ParentFont=True }

  if FSpin = NIL then EXIT;  { Children not yet created }

  { Force-assign the font to TSpinEdit. The standard CM_PARENTFONTCHANGED chain relies on
    ParentFont=True, but TSpinEdit can lose that flag during DFM loading or style changes.
    Restore ParentFont afterward so future propagation still works. }
  FSpin.Font.Assign(Self.Font);
  FSpin.ParentFont:= TRUE;

  { Back to the asked height: after a larger font the panel is still too tall. AlignControls makes it taller again when this font needs it }
  Height:= FAskedHeight;

  SetWidth;
end;


{ TSpinEdit.WMSize never lets the spin edit get shorter than its font needs (Vcl.Samples.Spin.pas:528-537), so alLeft cannot squeeze it into a short panel.
  Windows clips a child window to its parent, so a panel shorter than the spin edit cuts the bottom of the spin edit: the panel grows instead.
  Its own height comes from the DFM or from the constructor (22), and Segoe UI 9 at 96 DPI needs 24. }
procedure TCubicSpinEditSplit.AlignControls(AControl: TControl; var Rect: TRect);
begin
  inherited AlignControls(AControl, Rect);

  if (FSpin <> NIL)
  AND (FSpin.Top + FSpin.Height > ClientHeight)
  then
   begin
    FGrowing:= TRUE;
    TRY
      Height:= Height + (FSpin.Top + FSpin.Height - ClientHeight);
    FINALLY
      FGrowing:= FALSE;
    END;
   end;
end;


procedure TCubicSpinEditSplit.SetBounds(ALeft, ATop, AWidth, AHeight: Integer);
begin
  if NOT FGrowing
  AND (AHeight <> Height)
  then FAskedHeight:= AHeight;
  inherited;
end;


{ The VCL scales the current height. The panel may be taller than asked, so without this it would grow at each change of the scale }
procedure TCubicSpinEditSplit.ChangeScale(M, D: Integer; isDpiChange: Boolean);
VAR Asked: Integer;
begin
  Asked:= FAskedHeight;
  inherited;
  if M <> D
  then FAskedHeight:= MulDiv(Asked, M, D);
end;


procedure TCubicSpinEditSplit.SetParent(aParent: TWinControl);  { SetParent is called during construction AND also during destruction with aParent=nil }
begin
  inherited;
  if aParent <> NIL
  then SetWidth;
end;





{------------------------------------------------------------------------------------------------------------
   Input validation: Shows orange background when value is out of range.
   Note: Validation is active when MinValue and MaxValue are different. A range that starts at 0 (0..100) is checked too.
   MinValue = MaxValue (both are 0 by default) means "no range checking", as in the standard TSpinEdit.
------------------------------------------------------------------------------------------------------------}
procedure TCubicSpinEdit.Change;
begin
  { Skip validation if min/max are not configured. MinValue = MaxValue (both are zero by default) means no range, as in TSpinEdit.CheckValue.
    A range with one limit at 0 (0..60) is checked too. }
  if (MaxValue <> MinValue)
  AND ((Value > MaxValue) OR (Value < MinValue)) then    { Parentheses around OR are critical for correct precedence! }
   begin
     Color:= clOrange; // Orange indicates an out-of-range value
     EXIT;             // Don't call inherited - prevents OnChange from firing with invalid value
   end;

  Color:= clWindow;
  inherited;
end;


procedure Register;
begin
 RegisterComponents('LightSaber VCL', [TCubicSpinEdit]);
 RegisterComponents('LightSaber VCL', [TCubicSpinEditSplit]);
end;


end.

