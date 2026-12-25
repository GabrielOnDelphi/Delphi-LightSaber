UNIT LightVcl.Visual.RichEditResize;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  This component resizes itself as we add lines to it (instead of showing the vert scrollbars)

  Tester:
    C:\Projects\LightSaber\Demo\Tester All Visual Controls

  Also see:
    LightVcl.Visual.RichEdit.pas
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, Winapi.Messages,
  System.Classes, System.SysUtils, System.UITypes,
  Vcl.ExtCtrls, Vcl.ComCtrls, Vcl.Controls;


TYPE
  TRichEditResize = class(TRichEdit)
  private
    FMinHeight: Integer;
    procedure ResizeRichEdit;
  protected
    procedure CreateWnd; override;
    procedure Change; override;
  public
    constructor Create(AOwner: TComponent); override;
  published
    property MinHeight: Integer read FMinHeight write FMinHeight;
  end;

procedure Register;



IMPLEMENTATION

USES
  LightVcl.Common.VclUtils;


constructor TRichEditResize.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FMinHeight:= 50;
end;


{ Disables scrollbars after window creation since this control auto-resizes to fit content. }
procedure TRichEditResize.CreateWnd;
begin
  inherited CreateWnd;
  ScrollBars:= TScrollStyle.ssNone;
end;


procedure TRichEditResize.Change;
begin
  inherited;
  ResizeRichEdit;
end;


{ Calculates the required height based on text content and resizes both
  the control and its parent container accordingly. }
procedure TRichEditResize.ResizeRichEdit;
const
  PADDING = 5;
var
  LineHeight, ContentHeight, ParentHeight: Integer;
  TextRect: TRect;
  FirstPos, LastPos: TPoint;
  LastLine: Integer;
begin
  if (csDesigning in ComponentState) then EXIT;
  Assert(Parent <> NIL, 'TRichEditResize.ResizeRichEdit: Parent not assigned');

  LineHeight:= RichEditLineHeight(Font);      { The last line }

  { The lines above the last one: the distance the rich edit reports, because lines can differ in height (text formatted with a larger font, Chinese characters).
    EM_LINEFROMCHAR with MaxInt gives the index of the last line. Both positions move together when the text is scrolled. }
  LastLine:= Perform(EM_LINEFROMCHAR, WPARAM(MaxInt), 0);
  SendMessage(Handle, EM_POSFROMCHAR, WPARAM(@FirstPos), 0);
  SendMessage(Handle, EM_POSFROMCHAR, WPARAM(@LastPos), SendMessage(Handle, EM_LINEINDEX, LastLine, 0));

  { Calculate content height, respecting minimum height.
    TextRect.Top is the space above the first line: 1 pixel in a rich edit with a border, 0 without (measured). Height - ClientHeight is the border. }
  SendMessage(Handle, EM_GETRECT, 0, LPARAM(@TextRect));
  ContentHeight:= TextRect.Top + (LastPos.Y - FirstPos.Y) + LineHeight + (Height - ClientHeight);
  if ContentHeight < FMinHeight
  then ContentHeight:= FMinHeight;

  { Warn about incompatible parent configuration }
  Assert(NOT ((Parent is TPanel) AND TPanel(Parent).AutoSize),
    'TRichEditResize: Parent panel cannot be set to AutoSize');

  { Set the control height to match content }
  Height:= ContentHeight;

  { Resize parent to accommodate control position plus padding }
  ParentHeight:= Top + ContentHeight + PADDING;
  Parent.Height:= ParentHeight;
end;


procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TRichEditResize]);
end;



end.
