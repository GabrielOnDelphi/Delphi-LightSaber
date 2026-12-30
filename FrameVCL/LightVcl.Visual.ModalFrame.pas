UNIT LightVcl.Visual.ModalFrame;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   A bright blue frame and a blue title bar around the modal windows of a program with a VCL style.
   With a dark style, the thin dark frame of a dialog is hard to see on top of a window that has many lines.

   Usage: one call in the DPR, before the first form is created:
     UseModalFrames;
   A program that does not call it looks as before.

   It works for each form shown with ShowModal, also for the form that MessageDlg shows under a VCL style.
   It does not work for the windows that Windows draws itself: Application.MessageBox, the file dialogs, and any window without a VCL style.

   The frame is painted in the border of the window (the non-client area), so it covers no control and the client area keeps its size.
   The line is FRAME_SIZE pixels at 96 PPI, or as wide as the border that the style gives, when that is less.

   TModalFrameHook takes the place of the style hook of TForm. A form that is not modal is painted by the inherited hook.
   The inherited hook paints into a bitmap, the blue parts are painted over it, then the border is copied to the screen: no flicker.
   The caption buttons are found with WM_NCHITTEST, because the inherited hook keeps their places private.

   The colours follow the body of the window, measured, not the name of the style: see ModalFrameColors.

   Tests: UnitTesting\Test.LightVcl.Visual.ModalFrame.pas
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Types, System.UITypes, System.Math,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Themes;

CONST
  FRAME_SIZE = 5;                      { Pixels at 96 PPI }

TYPE
  TModalFrameColors = record
    Line : TColor;
    Title: TColor;
    Text : TColor;
  end;

  TModalFrameHook = class(TFormStyleHook)
  strict private
    FInactive: Boolean;
    function  zoneOf(HitCode, FromX, ToX, Y, Bottom: Integer): TRect;
    procedure paintButton(Canvas: TCanvas; HitCode: Integer; CONST Zone: TRect);
    procedure paintFrame(Canvas: TCanvas; CONST Border: TRect; Width, Height: Integer);
  strict protected
    procedure PaintNC(Canvas: TCanvas); override;
    procedure WndProc(var Message: TMessage); override;
  end;

procedure UseModalFrames;

{ Body: the colour of the window. Active = FALSE: another window has the focus, so the title is darker; the line stays. }
function  ModalFrameColors(Body: TColor; Active: Boolean): TModalFrameColors;


IMPLEMENTATION

USES
  LightVcl.Visual.SvgSpeedButton;


procedure UseModalFrames;
begin
  TCustomStyleEngine.RegisterStyleHook(TForm, TModalFrameHook);      { The hook that was registered last is the one used }
end;


function ModalFrameColors(Body: TColor; Active: Boolean): TModalFrameColors;
begin
  if ContrastRatio(clWhite, Body) >= ContrastRatio(clBlack, Body)
  then Result.Line:= RGB($6F, $B4, $FF)          { A dark window }
  else Result.Line:= RGB($1F, $6F, $D6);
  if Active
  then Result.Title:= RGB($2F, $69, $B6)
  else Result.Title:= RGB($27, $48, $75);
  Result.Text:= clWhite;
end;


{-------------------------------------------------------------------------------------------------------------
   TModalFrameHook
-------------------------------------------------------------------------------------------------------------}
procedure TModalFrameHook.WndProc(var Message: TMessage);
begin
  if Message.Msg = WM_NCACTIVATE
  then FInactive:= Message.WParam = 0;           { Before the inherited hook, which paints at once }
  inherited;
end;


procedure TModalFrameHook.PaintNC(Canvas: TCanvas);
VAR
  Window, Border: TRect;
  Corner: TPoint;
  Buffer: TBitmap;
  W, H: Integer;
begin
  if NOT (fsModal in Form.FormState) OR IsIconic(Handle) then
   begin
    inherited;
    EXIT;
   end;

  { # The four widths of the border }
  GetWindowRect(Handle, Window);
  Corner:= Point(0, 0);
  Winapi.Windows.ClientToScreen(Handle, Corner);
  W:= Window.Width;
  H:= Window.Height;
  Border.Left  := Corner.X - Window.Left;
  Border.Top   := Corner.Y - Window.Top;
  Border.Right := Window.Right  - Corner.X - Form.ClientWidth;
  Border.Bottom:= Window.Bottom - Corner.Y - Form.ClientHeight;

  Buffer:= TBitmap.Create;
  TRY
    Buffer.SetSize(W, H);
    inherited PaintNC(Buffer.Canvas);
    if Border.Top > 0
    then paintFrame(Buffer.Canvas, Border, W, H);
    BitBlt(Canvas.Handle, 0, 0, W, Border.Top, Buffer.Canvas.Handle, 0, 0, SRCCOPY);
    BitBlt(Canvas.Handle, 0, H - Border.Bottom, W, Border.Bottom, Buffer.Canvas.Handle, 0, H - Border.Bottom, SRCCOPY);
    BitBlt(Canvas.Handle, 0, 0, Border.Left, H, Buffer.Canvas.Handle, 0, 0, SRCCOPY);
    BitBlt(Canvas.Handle, W - Border.Right, 0, Border.Right, H, Buffer.Canvas.Handle, W - Border.Right, 0, SRCCOPY);
  FINALLY
    FreeAndNil(Buffer);
  END;
end;


procedure TModalFrameHook.paintFrame(Canvas: TCanvas; CONST Border: TRect; Width, Height: Integer);
CONST BUTTONS: array[0..3] of Integer = (HTCLOSE, HTMAXBUTTON, HTMINBUTTON, HTHELP);
VAR
  Colors: TModalFrameColors;
  Body: TColor;
  Zone, TextRect: TRect;
  Text: string;
  Icon: HICON;
  Code, Line, Size: Integer;
begin
  if seClient in Form.StyleElements
  then Body:= StyleServices.GetStyleColor(scWindow)
  else Body:= TForm(Form).Color;
  Colors:= ModalFrameColors(Body, NOT FInactive);
  Line  := Form.ScaleValue(FRAME_SIZE);

  { # The title bar }
  Canvas.Brush.Style:= bsSolid;
  Canvas.Brush.Color:= Colors.Title;
  Canvas.FillRect(Rect(0, 0, Width, Border.Top));
  TextRect:= Rect(Border.Left + Form.ScaleValue(4), 0, Width - Border.Right, Border.Top);

  Zone:= zoneOf(HTSYSMENU, 0, Min(Width, Form.ScaleValue(60)), Border.Top div 2, Border.Top);
  if NOT Zone.IsEmpty then
   begin
    Icon:= TForm(Form).Icon.Handle;
    if Icon = 0
    then Icon:= Application.Icon.Handle;
    Size:= Form.ScaleValue(16);
    DrawIconEx(Canvas.Handle, Zone.Left, (Border.Top - Size) div 2, Icon, Size, Size, 0, 0, DI_NORMAL);
    TextRect.Left:= Zone.Left + Size + Form.ScaleValue(6);
   end;

  for Code in BUTTONS do
   begin
    Zone:= zoneOf(Code, Max(0, Width - Form.ScaleValue(260)), Width, Border.Top div 2, Border.Top);
    if Zone.IsEmpty then CONTINUE;
    paintButton(Canvas, Code, Zone);
    TextRect.Right:= Min(TextRect.Right, Zone.Left);
   end;

  Text:= Form.Caption;
  Canvas.Font.Assign(Screen.CaptionFont);
  Canvas.Font.Height:= -Form.ScaleValue(12);
  Canvas.Font.Color := Colors.Text;
  Canvas.Brush.Style:= bsClear;
  DrawText(Canvas.Handle, PChar(Text), Length(Text), TextRect, Form.DrawTextBiDiModeFlags(DT_SINGLELINE OR DT_VCENTER OR DT_END_ELLIPSIS OR DT_NOPREFIX));

  { # The line at the left, the right and the bottom }
  Canvas.Brush.Style:= bsSolid;
  Canvas.Brush.Color:= Colors.Line;
  Canvas.FillRect(Rect(0, Border.Top, Min(Line, Border.Left), Height));
  Canvas.FillRect(Rect(Width - Min(Line, Border.Right), Border.Top, Width, Height));
  Canvas.FillRect(Rect(0, Height - Min(Line, Border.Bottom), Width, Height));
end;


{ The part of the title bar that answers WM_NCHITTEST with HitCode, on the line Y between FromX and ToX. Empty when there is none. }
function TModalFrameHook.zoneOf(HitCode, FromX, ToX, Y, Bottom: Integer): TRect;
VAR
  Window: TRect;
  i: Integer;

  function hits(X, Y: Integer): Boolean;
  begin
    Result:= SendMessage(Handle, WM_NCHITTEST, 0, MakeLParam(Word(Window.Left + X), Word(Window.Top + Y))) = HitCode;
  end;

begin
  Result:= TRect.Empty;
  GetWindowRect(Handle, Window);
  for i:= FromX to ToX - 1 do
    if hits(i, Y) then
     begin
      if Result.Right = 0
      then Result.Left:= i;
      Result.Right:= i + 1;
     end;
  if Result.Right = 0 then EXIT;

  Result.Top:= Y;
  while (Result.Top > 0) AND hits(Result.Left, Result.Top - 1) do
    Dec(Result.Top);
  Result.Bottom:= Y + 1;
  while (Result.Bottom < Bottom) AND hits(Result.Left, Result.Bottom) do
    Inc(Result.Bottom);
end;


{ The button is drawn here, not by the style: the buttons of a dark style have a black background, a black box on the blue title.
  Marlett is the Windows font of the caption symbols. }
procedure TModalFrameHook.paintButton(Canvas: TCanvas; HitCode: Integer; CONST Zone: TRect);
VAR
  Window, Place: TRect;
  Mouse: TPoint;
  Symbol: string;
begin
  GetWindowRect(Handle, Window);
  Place:= Zone;
  Place.Offset(Window.TopLeft);
  if GetCursorPos(Mouse) AND Place.Contains(Mouse) then
   begin
    Canvas.Brush.Style:= bsSolid;
    if HitCode = HTCLOSE
    then Canvas.Brush.Color:= RGB($C4, $2B, $1C)                     { Red, as Windows 11 does it }
    else Canvas.Brush.Color:= RGB($4A, $8B, $DE);
    Canvas.FillRect(Zone);
   end;

  case HitCode of
    HTCLOSE    : Symbol:= 'r';
    HTMINBUTTON: Symbol:= '0';
    HTHELP     : Symbol:= 's';
  else
    if IsZoomed(Handle)
    then Symbol:= '2'
    else Symbol:= '1';
  end;
  Canvas.Font.Name   := 'Marlett';
  Canvas.Font.Charset:= SYMBOL_CHARSET;
  Canvas.Font.Style  := [];
  Canvas.Font.Height := -Form.ScaleValue(13);
  Canvas.Font.Color  := clWhite;
  Canvas.Brush.Style := bsClear;
  Place:= Zone;
  DrawText(Canvas.Handle, PChar(Symbol), 1, Place, DT_SINGLELINE OR DT_VCENTER OR DT_CENTER OR DT_NOPREFIX);
end;


end.
