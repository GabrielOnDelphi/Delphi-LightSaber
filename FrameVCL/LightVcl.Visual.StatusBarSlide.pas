UNIT LightVcl.Visual.StatusBarSlide;

{=============================================================================================================
   2026.12.19
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   TStatusBarSlide - a status bar that loses no message when many come quickly.

   Every notice is a panel that slides in from the right. One panel is open: it shows its full text and takes
   all the free space. The other ones are narrow: tinted = not read yet, grey = read, the oldest on the left.
   A click on a narrow panel opens it. The mouse over the bar stops the clock, and a tooltip shows the full text.

   Which call for which message:
     ShowNotice    A message that is sent once: 'Project saved', '3 files copied'. Each one gets its turn.
     ShowProgress  A message whose value changes: 'Uploading 45%'. Each line replaces the one before at once, in an
                   area of its own at the right end. The area hides itself ProgressHideTime after the last line.
     SimpleText    A background text, for hints and details of the selected item. A new text replaces the old one at
                   once. It is visible only while no notice is on the bar.

   Usage:
     StatusBar.ShowNotice('Project saved');
     StatusBar.ShowNotice('The server did not answer', nkError);     // nkInfo, nkWarning, nkError: LightCore.NoticeQueue

     StatusBar.PinProgressBar;                                       // Optional: keep the area until HideProgress
     try
       ... StatusBar.ShowProgress('Uploading '+ IntToStr(i)+ '%');
     finally
       StatusBar.HideProgress;                                       // A pinned area stays for ever without this call
     end;

   Threads: the routines above and 'SimpleText:=' may be called from any thread. A call from another thread is passed
   to the main thread, and is dropped when the bar was freed in the meantime. Use everything else in the main thread.

   A main thread that is busy paints nothing. Call Update after ShowNotice or ShowProgress to paint the bar at once,
   as with a TStatusBar. A notice that opened while the program was busy keeps its full turn: the turn starts when the
   notice is painted.

   The bar does not write to the log. A program that needs a trace of a notice logs it itself.

   When which notice is shown: LightCore.NoticeQueue.pas. This unit only draws and passes the time on.

   Tester: Demo\VCL\Demo All Visual Controls\
=============================================================================================================}

INTERFACE

USES
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes, System.Types, System.Math, System.Generics.Collections,
  Vcl.Graphics, Vcl.Controls, Vcl.ExtCtrls, Vcl.Themes,
  LightCore.NoticeQueue;

TYPE
  TStatusBarSlide = class;

  { What a call from another thread holds instead of the bar, which can be freed before the main thread runs the call.
    An interface only because the last of these calls must free the link. }
  ISlideBarLink = interface
    function  Bar: TStatusBarSlide;                  { NIL after the bar was freed }
    procedure Cut;
  end;

  TSlideBarCall = reference to procedure(Bar: TStatusBarSlide);

  { A coordinate that moves to its target }
  TSlidePos = record
  private
    FFrom   : Double;
    FTarget : Double;
    FStartMs: Int64;
  public
    procedure JumpTo(Value: Double);
    procedure SlideTo(Value: Double; NowMs: Int64; Duration: Integer);
    function  At(NowMs: Int64; Duration: Integer): Double;
    function  Moving(NowMs: Int64; Duration: Integer): Boolean;
    property  Target: Double read FTarget;
  end;

  { One notice on the screen. It outlives the notice of the queue, until it has slid away }
  TSlidePanel = class
    Id     : Cardinal;
    Text   : string;
    Kind   : TNoticeKind;
    State  : TNoticeState;
    Leaving: Boolean;                                { Its notice is gone from the queue }
    Left   : TSlidePos;
    Right  : TSlidePos;
  end;

  TStatusBarSlide = class(TCustomControl)
  private
    FQueue        : TNoticeQueue;
    FProgress     : TNoticeProgress;
    FProgressLine : string;                          { What the progress area shows, also while it slides away }
    FProgressSize : TSlidePos;
    FPanels       : TObjectList<TSlidePanel>;        { From left to right }
    FTimer        : TTimer;
    FLink         : ISlideBarLink;
    FMouseInside  : Boolean;
    FSimpleText   : string;
    FInfoColor    : TColor;
    FWarningColor : TColor;
    FErrorColor   : TColor;
    FPanelWidth   : Integer;
    FProgressWidth: Integer;
    FSlideTime    : Integer;
    { Data }
    procedure inMainThread(CONST Call: TSlideBarCall);
    function  mouseIsOver: Boolean;
    procedure timerTick(Sender: TObject);
    procedure refresh;
    procedure syncPanels(NowMs: Int64);
    procedure placePanels(NowMs: Int64);
    procedure endSlides;
    function  isSliding(NowMs: Int64): Boolean;
    procedure startTimer(NowMs: Int64);
    function  progressEdge(NowMs: Int64): Integer;
    function  panelAt(X: Integer; NowMs: Int64): TSlidePanel;
    { Paint }
    function  background: TColor;
    function  kindColor(Kind: TNoticeKind): TColor;
    procedure drawText(CONST Text: string; R: TRect; TextColor: TColor; Dots: Boolean);
    procedure drawPanel(Panel: TSlidePanel; NowMs: Int64; Bkg: TColor; Last: Boolean);
    { Properties }
    procedure setSimpleText(CONST Value: string);
    function  getNumber(Index: Integer): Integer;
    procedure setNumber(Index, Value: Integer);
    function  getColor(Index: Integer): TColor;
    procedure setColor(Index: Integer; Value: TColor);
    { Messages }
    procedure CMMouseEnter  (var Message: TMessage);    message CM_MOUSEENTER;
    procedure CMMouseLeave  (var Message: TMessage);    message CM_MOUSELEAVE;
    procedure CMHintShow    (var Message: TCMHintShow); message CM_HINTSHOW;
    procedure CMStyleChanged(var Message: TMessage);    message CM_STYLECHANGED;
  protected
    procedure Paint; override;
    procedure Resize; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Update; override;                                                       { Paints the bar now, at the end of every slide }

    procedure ShowNotice(CONST Msg: string; Kind: TNoticeKind = nkInfo);              { From any thread }
    procedure ShowProgress(CONST Msg: string);                                        { From any thread }
    procedure PinProgressBar;                                                         { From any thread. The area stays until HideProgress }
    procedure HideProgress;                                                           { From any thread. Also removes the pin }
  published
    property SimpleText: string read FSimpleText write setSimpleText;                 { Write from any thread; read in the main thread }

    { Times in ms, counts in turns. What each one does: LightCore.NoticeQueue }
    property ShowTime        : Integer index 0 read getNumber write setNumber default DefShowTime;
    property MinShowTime     : Integer index 1 read getNumber write setNumber default DefMinShowTime;
    property MaxLag          : Integer index 2 read getNumber write setNumber default DefMaxLag;
    property ReadTurns       : Integer index 3 read getNumber write setNumber default DefReadTurns;
    property LastTurns       : Integer index 4 read getNumber write setNumber default DefLastTurns;
    property ProgressHideTime: Integer index 5 read getNumber write setNumber default DefHideTime;

    property ProgressWidth   : Integer index 6 read getNumber write setNumber default 25;    { Percent of the bar, 5 to 90 }
    property PanelWidth      : Integer index 7 read getNumber write setNumber default 48;    { Of a narrow panel, in pixels at 96 DPI. Smaller when many panels are on the bar }
    property SlideTime       : Integer index 8 read getNumber write setNumber default 250;   { ms. 0 = no animation }

    property InfoColor       : TColor  index 0 read getColor  write setColor  default $00D77800;
    property WarningColor    : TColor  index 1 read getColor  write setColor  default $000096FF;
    property ErrorColor      : TColor  index 2 read getColor  write setColor  default $002A2ADC;

    property Align default alBottom;
    property Anchors;
    property Color;
    property Constraints;
    property Enabled;
    property Font;
    property ParentColor;
    property ParentFont;
    property ParentShowHint default FALSE;
    property PopupMenu;
    property ShowHint default TRUE;                                                   { TRUE: without it there is no tooltip with the full text }
    property StyleElements;
    property Visible;
    property OnClick;
    property OnContextPopup;
    property OnDblClick;
    property OnMouseDown;
    property OnMouseMove;
    property OnMouseUp;
    property OnResize;
  end;


procedure Register;


IMPLEMENTATION

USES
  LightCore, LightVcl.Graph.Util, LightVcl.Visual.SvgSpeedButton;

CONST
  FrameMs     = 15;       { Between two frames of a slide }
  MouseMs     = 500;      { Between two checks that the mouse is still over the bar }
  MinTimerMs  = 10;       { USER_TIMER_MINIMUM }
  HintMs      = 60000;    { A long text needs more than the 2.5 s of Application.HintHidePause }

  { Pixels at 96 DPI }
  TextMargin  = 6;
  CornerSize  = 6;        { Also how much a panel reaches under the next one }
  StripeLeft  = 4;        { The bar in the colour of the kind, in an unread panel }
  StripeWidth = 3;


TYPE
  TSlideBarLink = class(TInterfacedObject, ISlideBarLink)
  private
    FBar: TStatusBarSlide;
  public
    constructor Create(aBar: TStatusBarSlide);
    function  Bar: TStatusBarSlide;
    procedure Cut;
  end;


constructor TSlideBarLink.Create(aBar: TStatusBarSlide);
begin
  inherited Create;
  FBar:= aBar;
end;


function TSlideBarLink.Bar: TStatusBarSlide;
begin
  Result:= FBar;
end;


procedure TSlideBarLink.Cut;
begin
  FBar:= NIL;
end;



{-------------------------------------------------------------------------------------------------------------
   TSlidePos
-------------------------------------------------------------------------------------------------------------}
procedure TSlidePos.JumpTo(Value: Double);
begin
  FFrom  := Value;
  FTarget:= Value;
end;


{ A slide to the target it already has goes on undisturbed }
procedure TSlidePos.SlideTo(Value: Double; NowMs: Int64; Duration: Integer);
begin
  if Value = FTarget then EXIT;
  FFrom   := At(NowMs, Duration);
  FTarget := Value;
  FStartMs:= NowMs;
end;


function TSlidePos.At(NowMs: Int64; Duration: Integer): Double;
VAR Rest: Double;
begin
  if NOT Moving(NowMs, Duration) then EXIT(FTarget);
  Rest  := 1- (NowMs- FStartMs) / Duration;              { 1 at the start, 0 at the end }
  Result:= FTarget+ (FFrom- FTarget)* Rest* Rest* Rest;  { Fast start, slow end }
end;


function TSlidePos.Moving(NowMs: Int64; Duration: Integer): Boolean;
begin
  Result:= (FFrom <> FTarget) AND (NowMs- FStartMs < Duration);
end;




{-------------------------------------------------------------------------------------------------------------
   TStatusBarSlide
-------------------------------------------------------------------------------------------------------------}
constructor TStatusBarSlide.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  ControlStyle:= ControlStyle+ [csOpaque]- [csAcceptsControls, csSetCaption];

  FQueue   := TNoticeQueue.Create;
  FProgress:= TNoticeProgress.Create;
  FPanels  := TObjectList<TSlidePanel>.Create(TRUE);
  FLink    := TSlideBarLink.Create(Self);

  FInfoColor    := $00D77800;
  FWarningColor := $000096FF;
  FErrorColor   := $002A2ADC;
  FProgressWidth:= 25;
  FPanelWidth   := 48;
  FSlideTime    := 250;

  { No Name: the form would save the timer with its settings }
  FTimer:= TTimer.Create(Self);
  FTimer.Enabled:= FALSE;
  FTimer.OnTimer:= timerTick;

  DoubleBuffered:= TRUE;
  ShowHint:= TRUE;
  Align   := alBottom;
  Height  := 23;
end;


destructor TStatusBarSlide.Destroy;
begin
  if FLink <> NIL                 { NIL when the constructor raised }
  then FLink.Cut;                 { First: a call that waits in the queue of the main thread must not reach this bar }
  inherited Destroy;              { Before the next lines: it can still send messages to this bar. It also frees the timer }
  FreeAndNil(FPanels);
  FreeAndNil(FProgress);
  FreeAndNil(FQueue);
end;


{ Runs Call in the main thread: now, or later when the caller is another thread.
  Call must not use a field of the bar through Self, only through its parameter. }
procedure TStatusBarSlide.inMainThread(CONST Call: TSlideBarCall);
VAR
  Link: ISlideBarLink;
  Later: TSlideBarCall;
begin
  if TThread.CurrentThread.ThreadID = MainThreadID
  then Call(Self)
  else
    begin
      Link := FLink;
      Later:= Call;
      TThread.Queue(NIL,
        procedure
        begin
          if Link.Bar <> NIL          { Only the main thread cuts the link, and it is the main thread that runs this }
          then Later(Link.Bar);
        end);
    end;
end;


procedure TStatusBarSlide.ShowNotice(CONST Msg: string; Kind: TNoticeKind = nkInfo);
begin
  inMainThread(
    procedure(Bar: TStatusBarSlide)
    begin
      Bar.FQueue.Add(Msg, Kind, TThread.GetTickCount64);
      Bar.refresh;
    end);
end;


procedure TStatusBarSlide.ShowProgress(CONST Msg: string);
begin
  inMainThread(
    procedure(Bar: TStatusBarSlide)
    begin
      Bar.FProgress.Show(Msg, TThread.GetTickCount64);
      Bar.refresh;
    end);
end;


procedure TStatusBarSlide.PinProgressBar;
begin
  inMainThread(
    procedure(Bar: TStatusBarSlide)
    begin
      Bar.FProgress.Pin;
      Bar.refresh;
    end);
end;


procedure TStatusBarSlide.HideProgress;
begin
  inMainThread(
    procedure(Bar: TStatusBarSlide)
    begin
      Bar.FProgress.Hide;
      Bar.refresh;
    end);
end;


procedure TStatusBarSlide.setSimpleText(CONST Value: string);
begin
  inMainThread(
    procedure(Bar: TStatusBarSlide)
    begin
      if Bar.FSimpleText <> Value then
        begin
          Bar.FSimpleText:= Value;
          Bar.Invalidate;
        end;
    end);
end;



{-------------------------------------------------------------------------------------------------------------
   Time
-------------------------------------------------------------------------------------------------------------}
procedure TStatusBarSlide.timerTick(Sender: TObject);
begin
  refresh;
end;


{ Brings everything to the present: the queue, the place of the panels, the timer }
procedure TStatusBarSlide.refresh;
VAR NowMs: Int64;
begin
  if csDestroying in ComponentState then EXIT;

  if ComponentState* [csLoading, csDesigning] = [] then
    begin
      NowMs:= TThread.GetTickCount64;
      FQueue.SetPaused(mouseIsOver, NowMs);      { Also moves the queue to NowMs }
      FProgress.Update(NowMs);
      syncPanels(NowMs);
      placePanels(NowMs);
      startTimer(NowMs);
    end;

  Invalidate;
end;


{ Asks Windows too: a CM_MOUSELEAVE that never came would stop the clock for ever }
function TStatusBarSlide.mouseIsOver: Boolean;
VAR P: TPoint;
begin
  if FMouseInside
  then FMouseInside:= HandleAllocated AND GetCursorPos(P) AND (WindowFromPoint(P) = Handle);
  Result:= FMouseInside;
end;


procedure TStatusBarSlide.startTimer(NowMs: Int64);
VAR Wait, ProgressWait: Integer;
begin
  if isSliding(NowMs)
  then Wait:= FrameMs
  else
    begin
      Wait:= FQueue.NextEventMs;
      if FMouseInside AND (FQueue.Count > 0)
      then Wait:= MouseMs;

      ProgressWait:= FProgress.NextEventMs(NowMs);
      if (ProgressWait >= 0) AND ((Wait < 0) OR (ProgressWait < Wait))
      then Wait:= ProgressWait;
    end;

  FTimer.Enabled:= Wait >= 0;
  if Wait >= 0
  then FTimer.Interval:= Max(Wait, MinTimerMs);
end;



{-------------------------------------------------------------------------------------------------------------
   Place of the panels
-------------------------------------------------------------------------------------------------------------}

{ Makes the panels follow the queue. The queue adds only at its end and never changes the order
  (a read notice that comes again gets a new Id), so a new panel always goes to the end too. }
procedure TStatusBarSlide.syncPanels(NowMs: Int64);
VAR
  i, p, Edge: Integer;
  Notice: TNotice;
  Panel: TSlidePanel;
begin
  for Panel in FPanels do
    Panel.Leaving:= TRUE;

  Edge:= progressEdge(NowMs);
  p:= 0;
  for i:= 0 to FQueue.Count- 1 do
    begin
      Notice:= FQueue[i];
      while (p < FPanels.Count) AND (FPanels[p].Id <> Notice.Id) do
        Inc(p);

      if p = FPanels.Count then
        begin
          Panel:= TSlidePanel.Create;
          FPanels.Add(Panel);
          Panel.Id:= Notice.Id;
          Panel.Left .JumpTo(Edge);                            { Hidden behind the right end; it slides in from there }
          Panel.Right.JumpTo(Edge+ ScaleValue(FPanelWidth));
        end;

      Panel:= FPanels[p];
      Panel.Leaving:= FALSE;
      Panel.Kind   := Notice.Kind;
      Panel.State  := Notice.State;
      Panel.Text   := Notice.Text;
      if Notice.Repeats > 1
      then Panel.Text:= '(x'+ IntToStr(Notice.Repeats)+ ') '+ Panel.Text;    { In front: the end of the text is cut in a narrow panel }
    end;

  if FProgress.Visible
  then FProgressLine:= FProgress.Text;
end;


{ Gives every panel its target }
procedure TStatusBarSlide.placePanels(NowMs: Int64);
VAR
  i, Others: Integer;
  ProgressSize, Room, Narrow, X, Size: Double;
  HasOpen: Boolean;
  Panel: TSlidePanel;
begin
  { # Progress area }
  if FProgress.Visible
  then ProgressSize:= Round(Width* FProgressWidth / 100)
  else ProgressSize:= 0;
  FProgressSize.SlideTo(ProgressSize, NowMs, FSlideTime);

  { # Panels that have slid away }
  for i:= FPanels.Count- 1 downto 0 do
    if FPanels[i].Leaving
    AND (FPanels[i].Left.Target = FPanels[i].Right.Target)
    AND NOT FPanels[i].Left .Moving(NowMs, FSlideTime)
    AND NOT FPanels[i].Right.Moving(NowMs, FSlideTime)
    then FPanels.Delete(i);

  { # Width of a narrow panel }
  HasOpen:= FALSE;
  Others := 0;
  for Panel in FPanels do
    if NOT Panel.Leaving then
      if Panel.State = nsOpen
      then HasOpen:= TRUE
      else Inc(Others);

  Room  := Max(0, Width- ProgressSize);
  Narrow:= ScaleValue(FPanelWidth);
  if Others > 0 then
    if HasOpen
    then Narrow:= Min(Narrow, Room / 2 / Others)               { The open panel keeps half of the bar }
    else Narrow:= Min(Narrow, Room / Others);

  { # Targets }
  X:= 0;
  for Panel in FPanels do
    begin
      if Panel.Leaving
      then Size:= 0
      else
        if Panel.State = nsOpen
        then Size:= Room- Others* Narrow
        else Size:= Narrow;
      Panel.Left .SlideTo(X, NowMs, FSlideTime);
      Panel.Right.SlideTo(X+ Size, NowMs, FSlideTime);
      X:= X+ Size;
    end;
end;


procedure TStatusBarSlide.endSlides;
VAR Panel: TSlidePanel;
begin
  for Panel in FPanels do
    begin
      Panel.Left .JumpTo(Panel.Left .Target);
      Panel.Right.JumpTo(Panel.Right.Target);
    end;
  FProgressSize.JumpTo(FProgressSize.Target);
end;


function TStatusBarSlide.isSliding(NowMs: Int64): Boolean;
VAR Panel: TSlidePanel;
begin
  for Panel in FPanels do
    if Panel.Left .Moving(NowMs, FSlideTime)
    OR Panel.Right.Moving(NowMs, FSlideTime)
    then EXIT(TRUE);
  Result:= FProgressSize.Moving(NowMs, FSlideTime);
end;


{ Where the notices end and the progress area begins }
function TStatusBarSlide.progressEdge(NowMs: Int64): Integer;
begin
  Result:= Width- Round(FProgressSize.At(NowMs, FSlideTime));
end;


function TStatusBarSlide.panelAt(X: Integer; NowMs: Int64): TSlidePanel;
VAR Panel: TSlidePanel;
begin
  if X < progressEdge(NowMs) then
    for Panel in FPanels do
      if NOT Panel.Leaving
      AND (X >= Panel.Left .At(NowMs, FSlideTime))
      AND (X <  Panel.Right.At(NowMs, FSlideTime))
      then EXIT(Panel);
  Result:= NIL;
end;


procedure TStatusBarSlide.Resize;
begin
  inherited;
  if ComponentState* [csLoading, csDestroying, csDesigning] = [] then
    begin
      placePanels(TThread.GetTickCount64);
      endSlides;
      Invalidate;
    end;
end;


{ The caller may be about to block the main thread, and then no timer message ends a slide that has begun }
procedure TStatusBarSlide.Update;
begin
  if (ComponentState* [csLoading, csDestroying, csDesigning] = [])
  AND isSliding(TThread.GetTickCount64) then
    begin
      endSlides;
      Invalidate;
    end;
  inherited Update;
end;



{-------------------------------------------------------------------------------------------------------------
   Mouse
-------------------------------------------------------------------------------------------------------------}
procedure TStatusBarSlide.CMMouseEnter(var Message: TMessage);
begin
  inherited;
  FMouseInside:= TRUE;
  refresh;
end;


procedure TStatusBarSlide.CMMouseLeave(var Message: TMessage);
begin
  inherited;
  FMouseInside:= FALSE;
  refresh;
end;


procedure TStatusBarSlide.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
VAR
  NowMs: Int64;
  Panel: TSlidePanel;
begin
  inherited;
  if Button <> mbLeft then EXIT;

  NowMs:= TThread.GetTickCount64;
  Panel:= panelAt(X, NowMs);
  if Panel <> NIL then
    begin
      FQueue.OpenNotice(Panel.Id, NowMs);
      refresh;                      { Also when it opened nothing: OpenNotice has moved the queue to NowMs }
    end;
end;


{ The tooltip holds the full text. CursorRect = one panel, so Windows asks again over the next panel }
procedure TStatusBarSlide.CMHintShow(var Message: TCMHintShow);
VAR
  NowMs: Int64;
  Edge: Integer;
  Panel: TSlidePanel;
begin
  inherited;
  NowMs:= TThread.GetTickCount64;
  Edge := progressEdge(NowMs);
  Panel:= panelAt(Message.HintInfo.CursorPos.X, NowMs);

  if Panel <> NIL
  then
    begin
      Message.HintInfo.HintStr    := Panel.Text;
      Message.HintInfo.CursorRect := Rect(Round(Panel.Left.Target), 0, Min(Edge, Round(Panel.Right.Target)), Height);
      Message.HintInfo.HideTimeout:= HintMs;
    end
  else
    if (Message.HintInfo.CursorPos.X >= Edge) AND (FProgressLine <> '') then
      begin
        Message.HintInfo.HintStr    := FProgressLine;
        Message.HintInfo.CursorRect := Rect(Edge, 0, Width, Height);
        Message.HintInfo.HideTimeout:= HintMs;
      end;
end;



{-------------------------------------------------------------------------------------------------------------
   Paint
-------------------------------------------------------------------------------------------------------------}
procedure TStatusBarSlide.CMStyleChanged(var Message: TMessage);
begin
  inherited;
  Invalidate;
end;


{ The colour of a panel of the active VCL style, or Color when no style paints this control }
function TStatusBarSlide.background: TColor;
VAR Style: TCustomStyleServices;
begin
  Style:= StyleServices(Self);
  if Style.Enabled AND NOT Style.IsSystemStyle AND (seClient in StyleElements)
  then Result:= StylePanelColor(Style)
  else Result:= ColorToRGB(Color);
end;


function TStatusBarSlide.kindColor(Kind: TNoticeKind): TColor;
begin
  case Kind of
    nkWarning: Result:= FWarningColor;
    nkError  : Result:= FErrorColor;
  else
    Result:= FInfoColor;
  end;
end;


procedure TStatusBarSlide.drawText(CONST Text: string; R: TRect; TextColor: TColor; Dots: Boolean);
CONST DotFlags: array[Boolean] of Cardinal = (0, DT_END_ELLIPSIS);
VAR Line: string;
begin
  if R.Right <= R.Left then EXIT;
  Line:= FlattenLineBreaks(Text);
  Canvas.Font.Color := TextColor;
  Canvas.Brush.Style:= bsClear;
  Winapi.Windows.DrawText(Canvas.Handle, PChar(Line), Length(Line), R, DT_SINGLELINE or DT_VCENTER or DT_NOPREFIX or DotFlags[Dots]);
  Canvas.Brush.Style:= bsSolid;
end;


procedure TStatusBarSlide.drawPanel(Panel: TSlidePanel; NowMs: Int64; Bkg: TColor; Last: Boolean);
VAR
  Fill, Contrast: TColor;
  R: TRect;
  Corner, TextLeft: Integer;
begin
  R:= Rect(Round(Panel.Left.At(NowMs, FSlideTime)), ScaleValue(1), Round(Panel.Right.At(NowMs, FSlideTime)), Height);
  if R.Right <= R.Left then EXIT;

  { # Colours }
  Contrast:= BestContrastColor(Bkg);
  case Panel.State of
    nsOpen   : Fill:= MixColors(kindColor(Panel.Kind), Bkg, 45);
    nsWaiting: Fill:= MixColors(kindColor(Panel.Kind), Bkg, 110);
  else
    Fill:= MixColors(Contrast, Bkg, 30);
  end;

  { # Frame }
  Corner:= ScaleValue(CornerSize);
  Canvas.Brush.Color:= Fill;
  Canvas.Pen.Color  := MixColors(Contrast, Bkg, 90);
  if Last
  then Canvas.RoundRect(R.Left, R.Top, R.Right, R.Bottom, Corner, Corner)
  else Canvas.RoundRect(R.Left, R.Top, R.Right+ Corner, R.Bottom, Corner, Corner);       { The next panel covers the end }

  { # Stripe }
  TextLeft:= R.Left+ ScaleValue(TextMargin);
  if Panel.State <> nsRead then
    begin
      Canvas.Brush.Color:= kindColor(Panel.Kind);
      Canvas.FillRect(Rect(R.Left+ ScaleValue(StripeLeft), R.Top+ ScaleValue(StripeLeft),
                  Min(R.Right, R.Left+ ScaleValue(StripeLeft+ StripeWidth)), R.Bottom- ScaleValue(StripeLeft)));
      TextLeft:= TextLeft+ ScaleValue(StripeWidth+ 2);
    end;

  { # Text }
  drawText(Panel.Text, Rect(TextLeft, R.Top, R.Right- ScaleValue(2), R.Bottom), BestContrastColor(Fill), Panel.State = nsOpen);
end;


procedure TStatusBarSlide.Paint;
VAR
  NowMs: Int64;
  i, Edge, Margin, SeenWidth: Integer;
  Bkg, TextColor: TColor;
  Panel: TSlidePanel;
  OpenIsSeen: Boolean;
begin
  NowMs := TThread.GetTickCount64;
  Edge  := progressEdge(NowMs);
  Margin:= ScaleValue(TextMargin);
  Bkg   := background;
  if Bkg = ColorToRGB(Color)
  then TextColor:= Font.Color
  else TextColor:= BestContrastColor(Bkg);

  Canvas.Font:= Font;
  Canvas.Brush.Style:= bsSolid;
  Canvas.Brush.Color:= Bkg;
  Canvas.FillRect(Rect(0, 0, Width, Height));

  { # Background text }
  if FQueue.Count = 0
  then drawText(FSimpleText, Rect(Margin, 0, Edge- Margin, Height), TextColor, TRUE);

  { # Notices }
  OpenIsSeen:= FALSE;
  for i:= 0 to FPanels.Count- 1 do
    begin
      Panel:= FPanels[i];
      drawPanel(Panel, NowMs, Bkg, i = FPanels.Count- 1);

      { Half of its width: the first frame of a slide shows nothing of it, and more notices can come before the slide ends }
      if (Panel.State = nsOpen) AND NOT Panel.Leaving then
        begin
          SeenWidth:= Min(Edge, Round(Panel.Right.At(NowMs, FSlideTime)))- Round(Panel.Left.At(NowMs, FSlideTime));
          OpenIsSeen:= SeenWidth >= (Panel.Right.Target- Panel.Left.Target) / 2;
        end;
    end;

  { # Progress area. It covers the notices that slide in from behind it }
  if Edge < Width then
    begin
      Canvas.Brush.Color:= Bkg;
      Canvas.FillRect(Rect(Edge, 0, Width, Height));
      Canvas.Brush.Color:= MixColors(BestContrastColor(Bkg), Bkg, 90);
      Canvas.FillRect(Rect(Edge, ScaleValue(3), Edge+ ScaleValue(1), Height- ScaleValue(3)));
      drawText(FProgressLine, Rect(Edge+ Margin, 0, Edge+ Round(Width* FProgressWidth / 100)- Margin, Height), TextColor, TRUE);
    end;

  { # The turn of the open notice starts now }
  if OpenIsSeen AND FQueue.MarkShown(NowMs)
  then startTimer(NowMs);
end;



{-------------------------------------------------------------------------------------------------------------
   Properties
-------------------------------------------------------------------------------------------------------------}
function TStatusBarSlide.getNumber(Index: Integer): Integer;
begin
  case Index of
    0: Result:= FQueue.ShowTime;
    1: Result:= FQueue.MinShowTime;
    2: Result:= FQueue.MaxLag;
    3: Result:= FQueue.ReadTurns;
    4: Result:= FQueue.LastTurns;
    5: Result:= FProgress.HideTime;
    6: Result:= FProgressWidth;
    7: Result:= FPanelWidth;
    8: Result:= FSlideTime;
  else
    raise EArgumentOutOfRangeException.Create('TStatusBarSlide.getNumber: '+ IntToStr(Index));
  end;
end;


procedure TStatusBarSlide.setNumber(Index, Value: Integer);
begin
  case Index of
    0: FQueue.ShowTime    := Value;                 { The queue raises on a value that makes no sense }
    1: FQueue.MinShowTime := Value;
    2: FQueue.MaxLag      := Value;
    3: FQueue.ReadTurns   := Value;
    4: FQueue.LastTurns   := Value;
    5: FProgress.HideTime := Value;
    6: FProgressWidth     := EnsureRange(Value, 5, 90);
    7: FPanelWidth        := Max(Value, 1);
    8: FSlideTime         := Max(Value, 0);
  else
    raise EArgumentOutOfRangeException.Create('TStatusBarSlide.setNumber: '+ IntToStr(Index));
  end;
  refresh;
end;


function TStatusBarSlide.getColor(Index: Integer): TColor;
begin
  Result:= kindColor(TNoticeKind(Index));
end;


procedure TStatusBarSlide.setColor(Index: Integer; Value: TColor);
begin
  case TNoticeKind(Index) of
    nkInfo   : FInfoColor   := Value;
    nkWarning: FWarningColor:= Value;
    nkError  : FErrorColor  := Value;
  end;
  Invalidate;
end;




procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TStatusBarSlide]);
end;


end.
