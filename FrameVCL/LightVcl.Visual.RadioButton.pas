UNIT LightVcl.Visual.RadioButton;

{=============================================================================================================
   2026.03
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
  A radio button that autoresizes exactly like TLabel
  It intercepts CMTextChanged where it recomputes the new Width

  Features:
      + property AutoSize -> Autoresize width to fit the text inside. The height grows when one line of text does not fit, and never shrinks.

  Note:
    AdjustBounds measures the text through the desktop DC, not through the control's own canvas,
    so the control resizes even before it has a window handle (in FormCreate, on an inactive TPageControl tab).

  Similar: https://stackoverflow.com/questions/9678029/automatically-resize-a-delphi-button

  Tester: c:\Projects\Testers\Cubic VCL tester GLOBAL\

  Issue:
  https://stackoverflow.com/questions/47476603/major-flaw-radio-buttons-are-randomly-checked-when-showing-their-parent-form

=============================================================================================================}

INTERFACE

{.$DEBUGINFO ON}

USES
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, Vcl.Graphics, Vcl.Controls, Vcl.StdCtrls;

TYPE
  TLightRadioButton = class(TRadioButton)
  private
    FAutoSize: Boolean;
    procedure AdjustBounds;
    procedure setAutoSize(b: Boolean);  reintroduce;
    procedure CMFontChanged(var Message: TMessage); message CM_FONTCHANGED;
    procedure CMTextChanged(var Message: TMessage); message CM_TEXTCHANGED;
    procedure CMStyleChanged(var Message: TMessage); message CM_STYLECHANGED;
  protected
     procedure CreateWnd; override;
     procedure Loaded; override;
     procedure UpdateStyleElements; override;
  public
     constructor Create(AOwner: TComponent); override;
  published
     property AutoSize: Boolean read FAutoSize write setAutoSize stored TRUE;
  end;


procedure Register;

IMPLEMENTATION

USES
  System.Math, Vcl.Themes;

const
  FALLBACK_GLYPH_WIDTH = 13;  // Classic (unthemed) radio button glyph width at 96 DPI
  GLYPH_GAP            = 4;   // Gap between glyph and text


{ The width of the glyph that is really painted beside the text, as the active VCL style/theme reports it.
  Under the Windows system style, Windows draws the radio button itself, with the radio glyph.
  Under a custom VCL style, TRadioButtonStyleHook paints it. That hook overrides only GetDrawState and WndProc (Vcl.StdCtrls.pas:1998-2004),
  so TCheckBoxStyleHook.Paint draws it (line 12060). Paint measures the CHECKBOX glyph tbCheckBoxCheckedNormal (line 12093)
  and starts the text 3 px after that width (lines 12089, 12124).
  A skin may have a radio glyph narrower than its checkbox glyph: CyanDusk.vsf has 15 against 16 px at 96 DPI.
  A control can have its own style (StyleName, also taken over from its parent). The hook paints with that style, not with the global one.
  Not covered: a control without seClient in StyleElements is painted by Windows, so it gets a few pixels too much.
  Same approach used by VCL's own TCheckListBox (Vcl.CheckLst.pas). }
function GetThemedRadioWidth(Control: TControl; DPI: Integer): Integer;
var
  DC: HDC;
  LSize: TSize;
  LStyle: TCustomStyleServices;
  Glyph: TThemedButton;
begin
  LStyle:= StyleServices(Control);
  if LStyle.Enabled then
  begin
    if LStyle.IsSystemStyle
    then Glyph:= tbRadioButtonUncheckedNormal
    else Glyph:= tbCheckBoxCheckedNormal;

    DC:= CreateCompatibleDC(0);
    try
      if LStyle.GetElementSize(DC, LStyle.GetElementDetails(Glyph), esActual, LSize, DPI) AND (LSize.Width > 0)
      then EXIT(LSize.Width);

      { Fallback to system style if custom style returns zero }
      LStyle:= TStyleManager.SystemStyle;
      if LStyle.GetElementSize(DC, LStyle.GetElementDetails(tbRadioButtonUncheckedNormal), esActual, LSize, DPI) AND (LSize.Width > 0)
      then EXIT(LSize.Width);
    finally
      DeleteDC(DC);
    end;
  end;

  { Final fallback for classic (unthemed) Windows }
  Result:= MulDiv(FALLBACK_GLYPH_WIDTH, DPI, 96);
end;


{ Returns the radio button glyph width for the given DPI.
  Never less than the classic glyph scaled to DPI: on a 96 PPI system the theme answered 13 px at 144 and at 192 PPI too
  (measured with ScaleForPPI, T102b), so the caption was cut by 6 and 10 px. Same fix as GetSysCheckWidth in LightVcl.Visual.CheckBox.pas.
  Why the theme answers so: [UNVERIFIED] GetThemePartSize may size the part for the memory DC, which has the system DPI. }
function GetSysRadioWidth(Control: TControl; DPI: Integer): Integer;
begin
  Result:= Max(GetThemedRadioWidth(Control, DPI), MulDiv(FALLBACK_GLYPH_WIDTH, DPI, 96));
end;


constructor TLightRadioButton.Create(AOwner : TComponent);
begin
  inherited Create(AOwner);
  FAutoSize:= FALSE;   { This must be false, otherwise AdjustBounds will be executed when we drop the control on a form and we don't have a Parent at that point. }
end;


procedure TLightRadioButton.AdjustBounds;
VAR
   DC: HDC;
   Canvas: TCanvas;
   DPI: Integer;
   GlyphWidth: Integer;
begin
 if not (csReading in ComponentState) and FAutoSize then
   begin
    // We need a canvas but this control has none. So we need to "produce" one.
    // Use HWND_DESKTOP instead of Handle - controls on inactive TPageControl tabs have no valid handle.
    // https://stackoverflow.com/questions/59107255/autoresizing-tcheckbox-like-tlabel
    Canvas:= TCanvas.Create;
    DC:= GetDC(HWND_DESKTOP);
    TRY
      Canvas.Handle:= DC;
      Canvas.Font:= Font;
      { The DPI the control is scaled to. VCL sets Font.PixelsPerInch when it scales the control (TFont.ChangeScale).
        Not GetDeviceCaps(DC, LOGPIXELSX): the desktop DC gives the system DPI, so on a monitor with another scale (per-monitor v2) the glyph was measured at the wrong size and the text was cut. }
      DPI:= Font.PixelsPerInch;
      GlyphWidth:= GetSysRadioWidth(Self, DPI) + MulDiv(GLYPH_GAP, DPI, 96);
      Width:= Canvas.TextWidth(Caption) + GlyphWidth;
      { Only grows: a height that the designer chose bigger than the text is part of the layout }
      if Height < Canvas.TextHeight('gp')
      then Height:= Canvas.TextHeight('gp');
    FINALLY
      Canvas.Handle:= 0;
      ReleaseDC(HWND_DESKTOP, DC);
      FreeAndNil(Canvas);
    END;
   end;
end;


procedure TLightRadioButton.setAutoSize(b: Boolean);
begin
  if FAutoSize <> b then
  begin
    FAutoSize := b;
    if b then AdjustBounds;
  end;
end;


procedure TLightRadioButton.CMTextChanged(var Message:TMessage);
begin
  inherited;
  AdjustBounds;
end;


procedure TLightRadioButton.CMFontChanged(var Message:TMessage);
begin
  inherited;
  if AutoSize
  then AdjustBounds;
end;


{ A live skin change (TStyleManager.SetStyle) and a Windows theme change reach every control of a form as CM_STYLECHANGED
  (TWinControl.WndProc broadcasts it, Vcl.Controls.pas:11324). The new style may have another glyph width, so measure again.
  Message.Result stays 0: TWinControl.Broadcast stops at the first control that returns non-zero (Vcl.Controls.pas:10319). }
procedure TLightRadioButton.CMStyleChanged(var Message: TMessage);
begin
  inherited;
  if AutoSize
  then AdjustBounds;
end;


{ A new StyleName of this control. TRadioButton.UpdateStyleElements only repaints, and the new style may have another glyph width. }
procedure TLightRadioButton.UpdateStyleElements;
begin
  inherited;
  if AutoSize
  then AdjustBounds;
end;


{ The second route of a skin change: a form gets no CM_STYLECHANGED when it has no window at the moment of SetStyle. Why it matters: TLightCheckBox.CreateWnd. }
procedure TLightRadioButton.CreateWnd;
begin
  inherited CreateWnd;
  if AutoSize
  then AdjustBounds;
end;


procedure TLightRadioButton.Loaded;
begin
  inherited Loaded;
  AdjustBounds;
end;


procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TLightRadioButton]);
end;


end.