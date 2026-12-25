UNIT LightVcl.Visual.CheckBox;

{=============================================================================================================
   Gabriel Moraru
   2026.03
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
  A checkbox that autoresizes exactly like TLabel
  It intercepts CMTextChanged where it recomputes the new Width

  Features:
      + property AutoSize ->  Autoresize width to fit the text inside. The height grows when one line of text does not fit, and never shrinks.

  Note:
    AdjustBounds measures the text through the desktop DC, not through the control's own canvas,
    so the control resizes even before it has a window handle (in FormCreate, on an inactive TPageControl tab).
    LoadForm never changes the width: for a checkbox it restores only State (TIniFileApp.ReadComp).

  Similar: https://stackoverflow.com/questions/9678029/automatically-resize-a-delphi-button

  Tester: c:\Projects\Testers\cubic VCL controls tester\

  HiDPI:
    The glyph width is asked from StyleServices at Font.PixelsPerInch, but never taken below 13 px scaled to that DPI (GetSysCheckWidth).
=============================================================================================================}

INTERFACE

{ $DEBUGINFO ON}

USES
  Winapi.Windows, Winapi.Messages,
  System.Classes, System.SysUtils,
  Vcl.Graphics, Vcl.Controls, Vcl.StdCtrls;

TYPE
  TLightCheckBox = class(TCheckBox)
  private
    FAutoSize: Boolean;
    procedure AdjustBounds;
    procedure setAutoSize(b: Boolean);  reintroduce;  // Don't overload. We want to hide original method. http://docwiki.embarcadero.com/RADStudio/Sydney/en/Methods_(Delphi)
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
  FALLBACK_GLYPH_WIDTH = 13;  // Classic (unthemed) checkbox glyph width at 96 DPI
  GLYPH_GAP            = 4;   // Gap between glyph and text


{ The glyph width that the style of the control reports. A control can have its own style (StyleName, also taken over from its parent):
  TCheckBoxStyleHook.Paint draws with that style, not with the global one, and the glyphs differ by up to 5 px at 96 DPI.
  Not covered: a control without seClient in StyleElements is painted by Windows, so it gets a few pixels too much.
  Same approach used by VCL's own TCheckListBox (Vcl.CheckLst.pas). }
function GetThemedCheckWidth(Control: TControl; DPI: Integer): Integer;
var
  DC: HDC;
  LSize: TSize;
  LStyle: TCustomStyleServices;
begin
  LStyle:= StyleServices(Control);
  if LStyle.Enabled then
  begin
    DC:= CreateCompatibleDC(0);
    try
      if LStyle.GetElementSize(DC, LStyle.GetElementDetails(tbCheckBoxUncheckedNormal), esActual, LSize, DPI) AND (LSize.Width > 0)
      then EXIT(LSize.Width);

      { Fallback to system style if custom style returns zero }
      LStyle:= TStyleManager.SystemStyle;
      if LStyle.GetElementSize(DC, LStyle.GetElementDetails(tbCheckBoxUncheckedNormal), esActual, LSize, DPI) AND (LSize.Width > 0)
      then EXIT(LSize.Width);
    finally
      DeleteDC(DC);
    end;
  end;

  { Final fallback for classic (unthemed) Windows }
  Result:= MulDiv(FALLBACK_GLYPH_WIDTH, DPI, 96);
end;


{ Returns the checkbox glyph width for the given DPI.
  Never less than the classic glyph scaled to DPI: on a 96 PPI system the theme answered 13 px at 144 and at 192 PPI too
  (measured with ScaleForPPI, T102), so the caption was cut by 6 and 10 px.
  Why the theme answers so: [UNVERIFIED] GetThemePartSize may size the part for the memory DC, which has the system DPI. }
function GetSysCheckWidth(Control: TControl; DPI: Integer): Integer;
begin
  Result:= Max(GetThemedCheckWidth(Control, DPI), MulDiv(FALLBACK_GLYPH_WIDTH, DPI, 96));
end;


constructor TLightCheckBox.Create(AOwner : TComponent);
begin
  inherited Create(AOwner);
  FAutoSize:= FALSE;   { This must be false, otherwise AdjustBounds will be executed when we drop the control on a form and we don't have a Parent at that point. }
end;


procedure TLightCheckBox.AdjustBounds;
VAR
   DC: HDC;
   Canvas: TCanvas;
   DPI: Integer;
   CheckWidth: Integer;
begin
 if NOT (csReading in ComponentState) AND FAutoSize then
   begin
    // Don't use HandleAllocated. It will cause the control not to be updated when placed in the inactive tab of a PageControl.
    // https://stackoverflow.com/questions/59107255/autoresizing-tcheckbox-like-tlabel?noredirect=1#comment104450251_59107255
    // We need a canvas but this control has none:
    // TPageControl initializes only the page that is currently selected.
    // Other pages have no valid handle, so components placed on them have no handle either.
    // To fix: get DeviceContext from DesktopWindow.
    // https://stackoverflow.com/questions/59107255/autoresizing-tcheckbox-like-tlabel
    Canvas:= TCanvas.Create;
    DC:= GetDC(HWND_DESKTOP);
    TRY
      Canvas.Handle:= DC;
      Canvas.Font:= Font;
      { The DPI the control is scaled to. VCL sets Font.PixelsPerInch when it scales the control (TFont.ChangeScale).
        Not GetDeviceCaps(DC, LOGPIXELSX): the desktop DC gives the system DPI, so on a monitor with another scale (per-monitor v2) the glyph was measured at the wrong size and the text was cut. }
      DPI:= Font.PixelsPerInch;
      CheckWidth:= GetSysCheckWidth(Self, DPI) + MulDiv(GLYPH_GAP, DPI, 96);
      Width:= Canvas.TextWidth(Caption) + CheckWidth;
      { Only grows: a height that the designer chose bigger than the text is part of the layout }
      if Height < Canvas.TextHeight('gp')
      then Height:= Canvas.TextHeight('gp');
    FINALLY
      Canvas.Handle:= 0;  { Detach handle before releasing DC }
      ReleaseDC(HWND_DESKTOP, DC);  { Must release to the same window we got it from }
      FreeAndNil(Canvas);
    END;
   end;
end;


procedure TLightCheckBox.setAutoSize(b: Boolean);
begin
  if FAutoSize <> b then
  begin
    FAutoSize := b;
    if b then AdjustBounds;
  end;
end;


procedure TLightCheckBox.CMTextChanged(var Message:TMessage);
begin
  inherited;  { Call inherited to ensure proper base class behavior }
  Invalidate;
  AdjustBounds;
end;


procedure TLightCheckBox.CMFontChanged(var Message:TMessage);
begin
  inherited;
  if AutoSize
  then AdjustBounds;
end;


{ A live skin change (TStyleManager.SetStyle) and a Windows theme change reach every control of a form as CM_STYLECHANGED
  (TWinControl.WndProc broadcasts it, Vcl.Controls.pas:11324). The new style may have another glyph width, so measure again.
  Message.Result stays 0: TWinControl.Broadcast stops at the first control that returns non-zero (Vcl.Controls.pas:10319). }
procedure TLightCheckBox.CMStyleChanged(var Message: TMessage);
begin
  inherited;
  if AutoSize
  then AdjustBounds;
end;


{ A new StyleName of this control. TCustomCheckBox.UpdateStyleElements only repaints, and the new style may have another glyph width. }
procedure TLightCheckBox.UpdateStyleElements;
begin
  inherited;
  if AutoSize
  then AdjustBounds;
end;


{ The second route of a skin change: a form gets no CM_STYLECHANGED when it has no window at the moment of SetStyle (Vcl.Themes.pas:6135).
  A popup child of the main form (the default with MainFormOnTaskbar) loses its window that way: the main form recreates its own window
  on a style change and destroys the windows of its popup children with it (Vcl.Forms.pas:8088-8098).
  The window is created again later, under the new style, so measure again here. }
procedure TLightCheckBox.CreateWnd;
begin
  inherited CreateWnd;
  if AutoSize
  then AdjustBounds;
end;


procedure TLightCheckBox.Loaded;
begin
  inherited Loaded;
  AdjustBounds;
end;


procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TLightCheckBox]);
end;



end.

