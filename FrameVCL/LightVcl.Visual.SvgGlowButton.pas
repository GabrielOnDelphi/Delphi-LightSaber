UNIT LightVcl.Visual.SvgGlowButton;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   TLightSvgGlowButton - a toolbar button with a solid SVG icon, a caption below it, a lit state and a glow under the mouse.

   One control: icon and caption are drawn by the same control, so nothing happens when the mouse goes from the icon to the caption.
   The button draws its whole face itself and never asks the VCL style for it.

   Four looks, chosen by two facts: Lit (set by the program) and hot (the mouse is on the face):
     not Lit, no mouse   FillColor,       FrameColor,       InkColor
     Lit,     no mouse   LitFillColor,    LitFrameColor,    LitInkColor
     not Lit, mouse      HotFillColor,    HotFrameColor,    HotInkColor, with glow and shadow
     Lit,     mouse      HotLitFillColor, HotLitFrameColor, HotInkColor, with glow and shadow
   clNone for a fill or a frame: it is not drawn. The default colours are made for a dark background.
   Ink is the colour of the icon and of the caption. Font.Color is not used.
   A disabled button has no look of its own, it only never gets hot.

   Face and bounds: the glow needs room around the face, so the control is larger than its face by GlowSize on each side.
     FaceRect      - the visible button, in client coordinates.
     SetFaceBounds - places the button by its face, in coordinates of the parent.
     The bounds of two neighbours may overlap. The mouse counts only on the face (CM_HITTEST), and a mouse button that is released outside the face makes no click.

   Sizes: every published size is a 96-PPI number, scaled with ScaleFactor when it is used. Font and bounds are scaled by the VCL.

   Base class: TGraphicControl. It is transparent, takes no keyboard focus and cannot hold other controls.
     The parent paints below it, so the parent should be double buffered.

   Drawing: shadow, glow, frame and fill are blended into one bitmap with an alpha channel, one bitmap for each look, kept until a size or a colour changes.
     The icon is drawn with GDI+ (RenderSvgGlyph). No Skia, no DLL.

   Usage:
     Btn:= TLightSvgGlowButton.Create(Self);
     Btn.Parent := Panel1;
     Btn.SvgText:= '<svg viewBox="0 0 24 24"><path d="M4 4.5 L15.5 12 L4 19.5 Z"/></svg>';
     Btn.Caption:= 'Play';
     Btn.SetFaceBounds(Rect(14, 14, 70, 68));
     Btn.OnClick:= PlayClick;

   SvgText raises ESvgError (LightCore.SvgShapes) when the text cannot be read, when it is assigned.

   Tests: UnitTesting\Test.LightVcl.Visual.SvgGlowButton.pas
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes, System.Math, System.Types,
  Winapi.Windows, Winapi.Messages,
  Vcl.Graphics, Vcl.Controls,
  LightCore.SvgShapes;

TYPE
  TLightSvgGlowButton = class(TGraphicControl)
  private
    FSvgText: string;
    FImage: TSvgImage;
    FLit: Boolean;
    FMouseInside: Boolean;
    FFillColor, FFrameColor, FInkColor: TColor;
    FLitFillColor, FLitFrameColor, FLitInkColor: TColor;
    FHotFillColor, FHotFrameColor, FHotInkColor: TColor;
    FHotLitFillColor, FHotLitFrameColor: TColor;
    FGlowColor, FShadowColor: TColor;
    FCornerRadius, FFrameWidth, FGlyphSize, FCaptionHeight, FGlowSize, FShadowOffset: Integer;
    FFaces : array[Boolean, Boolean] of TBitmap;     { Index: Lit, hot. NIL: not drawn yet }
    FGlyphs: array[Boolean, Boolean] of TBitmap;
    FCacheSize: TSize;
    FCacheScale: Single;
    procedure setSvgText(CONST Value: string);
    procedure setLit(Value: Boolean);
    procedure setColor(Index: Integer; Value: TColor);
    function  getColor(Index: Integer): TColor;
    procedure setSize(Index: Integer; Value: Integer);
    function  getSize(Index: Integer): Integer;
    procedure clearCache;
    procedure checkCache;
    function  colorField(Index: Integer): PColor;
    function  sizeField(Index: Integer): PInteger;
    function  drawFace(ForLit, ForHot: Boolean): TBitmap;
    function  ink(ForHot: Boolean): TColor;
    procedure CMMouseEnter (var Message: TMessage);      message CM_MOUSEENTER;
    procedure CMMouseLeave (var Message: TMessage);      message CM_MOUSELEAVE;
    procedure CMHitTest    (var Message: TCMHitTest);    message CM_HITTEST;
    procedure CMHintShow   (var Message: TCMHintShow);   message CM_HINTSHOW;
    procedure CMTextChanged(var Message: TMessage);      message CM_TEXTCHANGED;
    procedure WMLButtonUp  (var Message: TWMLButtonUp);  message WM_LBUTTONUP;
  protected
    procedure Paint; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    function  FaceRect: TRect;                       { The visible button, in client coordinates }
    procedure SetFaceBounds(CONST Face: TRect);      { Face: in coordinates of the parent }
  published
    property SvgText: string  read FSvgText write setSvgText;
    property Lit    : Boolean read FLit     write setLit default FALSE;

    property FillColor       : TColor index  0 read getColor write setColor default clNone;
    property FrameColor      : TColor index  1 read getColor write setColor default clNone;
    property InkColor        : TColor index  2 read getColor write setColor default TColor($BB957F);
    property LitFillColor    : TColor index  3 read getColor write setColor default TColor($864A1F);
    property LitFrameColor   : TColor index  4 read getColor write setColor default TColor($E2904A);
    property LitInkColor     : TColor index  5 read getColor write setColor default clWhite;
    property HotFillColor    : TColor index  6 read getColor write setColor default TColor($B6692F);
    property HotFrameColor   : TColor index  7 read getColor write setColor default TColor($FFC08C);
    property HotInkColor     : TColor index  8 read getColor write setColor default clWhite;
    property HotLitFillColor : TColor index  9 read getColor write setColor default TColor($CB7636);
    property HotLitFrameColor: TColor index 10 read getColor write setColor default TColor($FFE7D4);
    property GlowColor       : TColor index 11 read getColor write setColor default TColor($FFA85A);
    property ShadowColor     : TColor index 12 read getColor write setColor default clBlack;

    { 96-PPI numbers }
    property CornerRadius : Integer index 0 read getSize write setSize default 8;
    property FrameWidth   : Integer index 1 read getSize write setSize default 1;
    property GlyphSize    : Integer index 2 read getSize write setSize default 24;
    property CaptionHeight: Integer index 3 read getSize write setSize default 18;    { The strip at the bottom of the face, inside the frame }
    property GlowSize     : Integer index 4 read getSize write setSize default 6;     { The glow ends so many pixels outside the face }
    property ShadowOffset : Integer index 5 read getSize write setSize default 3;     { The shadow stands so many pixels lower than the face }

    property Action;
    property Align;
    property Anchors;
    property Caption;
    property Constraints;
    property Enabled;
    property Font;
    property ParentFont;
    property ParentShowHint;
    property PopupMenu;
    property ShowHint;
    property Visible;
    property OnClick;
    property OnContextPopup;
    property OnMouseDown;
    property OnMouseEnter;
    property OnMouseLeave;
    property OnMouseMove;
    property OnMouseUp;
  end;

procedure Register;


IMPLEMENTATION

USES
  LightVcl.Visual.SvgSpeedButton;     { RenderSvgGlyph }

CONST
  GLOW_STRENGTH   = 1.25;     { The blurred face times this number, at most 1 }
  SHADOW_STRENGTH = 0.75;

TYPE
  { One number from 0 to 1 for each pixel }
  TMask = record
    W, H: Integer;
    V: TArray<Single>;
    constructor Rounded(AWidth, AHeight: Integer; CONST Box: TRectF; Radius: Single);
    procedure Blur(Sigma: Single);
  end;

  { Premultiplied colours, 0 to 1 }
  TLayers = record
    W, H: Integer;
    R, G, B, A: TArray<Single>;
    constructor Create(AWidth, AHeight: Integer);
    procedure Add(CONST Mask: TMask; Color: TColor);
    function  ToBitmap: TBitmap;
  end;


{-------------------------------------------------------------------------------------------------------------
   MASK
-------------------------------------------------------------------------------------------------------------}

{ A filled rectangle with round corners. A pixel at the edge gets the part of it that is covered, from the distance of its centre to the edge. }
constructor TMask.Rounded(AWidth, AHeight: Integer; CONST Box: TRectF; Radius: Single);
VAR
  x, y: Integer;
  DX, DY, Dist: Single;
begin
  W:= AWidth;
  H:= AHeight;
  V:= NIL;
  SetLength(V, W * H);
  Radius:= Max(0, Min(Radius, Min(Box.Width, Box.Height) / 2));
  for y:= 0 to H - 1 do
    for x:= 0 to W - 1 do
      begin
        { Distance to the rectangle that is smaller by Radius on each side }
        DX:= Abs(x + 0.5 - (Box.Left + Box.Right)  / 2) - (Box.Width  / 2 - Radius);
        DY:= Abs(y + 0.5 - (Box.Top  + Box.Bottom) / 2) - (Box.Height / 2 - Radius);
        Dist:= Sqrt(Sqr(Max(DX, 0)) + Sqr(Max(DY, 0))) + Min(Max(DX, DY), 0) - Radius;
        V[y * W + x]:= EnsureRange(0.5 - Dist, 0, 1);
      end;
end;


{ Gaussian blur: first along the rows, then along the columns. Outside the mask is 0. }
procedure TMask.Blur(Sigma: Single);
VAR
  Weights, Target: TArray<Single>;
  Reach, i: Integer;
  Sum: Single;

  procedure pass(CONST Source: TArray<Single>; Step, Count, LineStep, Lines: Integer);
  VAR
    Line, k, n: Integer;
    Total: Single;
  begin
    for Line:= 0 to Lines - 1 do
      for k:= 0 to Count - 1 do
        begin
          Total:= 0;
          for n:= Max(-Reach, -k) to Min(Reach, Count - 1 - k) do
            Total:= Total + Source[Line * LineStep + (k + n) * Step] * Weights[Abs(n)];
          Target[Line * LineStep + k * Step]:= Total;
        end;
  end;

begin
  if Sigma <= 0 then EXIT;
  Reach:= Ceil(3 * Sigma);
  SetLength(Weights, Reach + 1);
  Sum:= 0;
  for i:= 0 to Reach do
    begin
      Weights[i]:= Exp(-Sqr(i) / (2 * Sqr(Sigma)));
      if i = 0
      then Sum:= Sum + Weights[i]
      else Sum:= Sum + 2 * Weights[i];
    end;
  for i:= 0 to Reach do
    Weights[i]:= Weights[i] / Sum;

  SetLength(Target, W * H);
  pass(V, 1, W, W, H);
  V:= Target;
  Target:= NIL;
  SetLength(Target, W * H);
  pass(V, W, H, 1, W);
  V:= Target;
end;


{-------------------------------------------------------------------------------------------------------------
   LAYERS
-------------------------------------------------------------------------------------------------------------}

constructor TLayers.Create(AWidth, AHeight: Integer);
begin
  W:= AWidth;
  H:= AHeight;
  R:= NIL;
  G:= NIL;
  B:= NIL;
  A:= NIL;
  SetLength(R, W * H);     { SetLength fills with 0: transparent }
  SetLength(G, W * H);
  SetLength(B, W * H);
  SetLength(A, W * H);
end;


{ Color goes over what is there, as opaque as Mask says }
procedure TLayers.Add(CONST Mask: TMask; Color: TColor);
VAR
  RGB: Cardinal;
  i: Integer;
  M: Single;
begin
  RGB:= Cardinal(ColorToRGB(Color));
  for i:= 0 to High(A) do
    begin
      M:= Mask.V[i];
      R[i]:= GetRValue(RGB) / 255 * M + R[i] * (1 - M);
      G[i]:= GetGValue(RGB) / 255 * M + G[i] * (1 - M);
      B[i]:= GetBValue(RGB) / 255 * M + B[i] * (1 - M);
      A[i]:= M + A[i] * (1 - M);
    end;
end;


function TLayers.ToBitmap: TBitmap;
VAR
  x, y, i: Integer;
  Px: PRGBQuad;

  function toByte(Value: Single): Byte;
  begin
    Result:= EnsureRange(Round(Value * 255), 0, 255);
  end;

begin
  Result:= TBitmap.Create;
  try
    Result.PixelFormat:= pf32bit;
    Result.SetSize(W, H);
    Result.AlphaFormat:= afPremultiplied;     { Canvas.Draw then blends it }
    for y:= 0 to H - 1 do
      begin
        Px:= Result.ScanLine[y];
        for x:= 0 to W - 1 do
          begin
            i:= y * W + x;
            Px.rgbRed     := toByte(R[i]);
            Px.rgbGreen   := toByte(G[i]);
            Px.rgbBlue    := toByte(B[i]);
            Px.rgbReserved:= toByte(A[i]);
            Inc(Px);
          end;
      end;
  except
    FreeAndNil(Result);
    raise;
  end;
end;


{-------------------------------------------------------------------------------------------------------------
   TLightSvgGlowButton
-------------------------------------------------------------------------------------------------------------}

constructor TLightSvgGlowButton.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  { Without csDoubleClicks the second press of a fast double click is a normal press, so each press makes a click }
  ControlStyle:= ControlStyle - [csOpaque, csDoubleClicks];

  FFillColor       := clNone;
  FFrameColor      := clNone;
  FInkColor        := TColor($BB957F);
  FLitFillColor    := TColor($864A1F);
  FLitFrameColor   := TColor($E2904A);
  FLitInkColor     := clWhite;
  FHotFillColor    := TColor($B6692F);
  FHotFrameColor   := TColor($FFC08C);
  FHotInkColor     := clWhite;
  FHotLitFillColor := TColor($CB7636);
  FHotLitFrameColor:= TColor($FFE7D4);
  FGlowColor       := TColor($FFA85A);
  FShadowColor     := clBlack;

  FCornerRadius    := 8;
  FFrameWidth      := 1;
  FGlyphSize       := 24;
  FCaptionHeight   := 18;
  FGlowSize        := 6;
  FShadowOffset    := 3;

  SetBounds(0, 0, 68, 66);     { A face of 56 x 54 }
end;


destructor TLightSvgGlowButton.Destroy;
begin
  clearCache;
  inherited Destroy;
end;


{-------------------------------------------------------------------------------------------------------------
   PROPERTIES
-------------------------------------------------------------------------------------------------------------}

function TLightSvgGlowButton.colorField(Index: Integer): PColor;
begin
  case Index of
     0: Result:= @FFillColor;
     1: Result:= @FFrameColor;
     2: Result:= @FInkColor;
     3: Result:= @FLitFillColor;
     4: Result:= @FLitFrameColor;
     5: Result:= @FLitInkColor;
     6: Result:= @FHotFillColor;
     7: Result:= @FHotFrameColor;
     8: Result:= @FHotInkColor;
     9: Result:= @FHotLitFillColor;
    10: Result:= @FHotLitFrameColor;
    11: Result:= @FGlowColor;
    12: Result:= @FShadowColor;
  else
    raise EArgumentOutOfRangeException.Create('TLightSvgGlowButton: no colour ' + IntToStr(Index));
  end;
end;


function TLightSvgGlowButton.sizeField(Index: Integer): PInteger;
begin
  case Index of
    0: Result:= @FCornerRadius;
    1: Result:= @FFrameWidth;
    2: Result:= @FGlyphSize;
    3: Result:= @FCaptionHeight;
    4: Result:= @FGlowSize;
    5: Result:= @FShadowOffset;
  else
    raise EArgumentOutOfRangeException.Create('TLightSvgGlowButton: no size ' + IntToStr(Index));
  end;
end;


function TLightSvgGlowButton.getColor(Index: Integer): TColor;
begin
  Result:= colorField(Index)^;
end;


procedure TLightSvgGlowButton.setColor(Index: Integer; Value: TColor);
begin
  if Value = colorField(Index)^ then EXIT;
  colorField(Index)^:= Value;
  clearCache;
  Invalidate;
end;


function TLightSvgGlowButton.getSize(Index: Integer): Integer;
begin
  Result:= sizeField(Index)^;
end;


procedure TLightSvgGlowButton.setSize(Index: Integer; Value: Integer);
begin
  Value:= Max(0, Value);
  if Value = sizeField(Index)^ then EXIT;
  sizeField(Index)^:= Value;
  clearCache;
  Invalidate;
end;


procedure TLightSvgGlowButton.setSvgText(CONST Value: string);
begin
  if Value = FSvgText then EXIT;
  if Value = ''
  then FImage:= Default(TSvgImage)
  else FImage:= ParseSvg(Value);     { Raises before anything changes }
  FSvgText:= Value;
  clearCache;
  Invalidate;
end;


procedure TLightSvgGlowButton.setLit(Value: Boolean);
begin
  if Value = FLit then EXIT;
  FLit:= Value;
  Invalidate;
end;


{-------------------------------------------------------------------------------------------------------------
   PLACE AND MOUSE
-------------------------------------------------------------------------------------------------------------}

function TLightSvgGlowButton.FaceRect: TRect;
begin
  Result:= ClientRect;
  Result.Inflate(-ScaleValue(FGlowSize), -ScaleValue(FGlowSize));
end;


procedure TLightSvgGlowButton.SetFaceBounds(CONST Face: TRect);
VAR R: TRect;
begin
  R:= Face;
  R.Inflate(ScaleValue(FGlowSize), ScaleValue(FGlowSize));
  BoundsRect:= R;
end;


procedure TLightSvgGlowButton.CMMouseEnter(var Message: TMessage);
begin
  inherited;
  if FMouseInside then EXIT;
  FMouseInside:= TRUE;
  if Enabled then Invalidate;
end;


procedure TLightSvgGlowButton.CMMouseLeave(var Message: TMessage);
begin
  inherited;
  if NOT FMouseInside then EXIT;
  FMouseInside:= FALSE;
  if Enabled then Invalidate;
end;


procedure TLightSvgGlowButton.CMHitTest(var Message: TCMHitTest);
begin
  if FaceRect.Contains(SmallPointToPoint(Message.Pos))
  then Message.Result:= HTCLIENT
  else Message.Result:= HTNOWHERE;
end;


{ The hint belongs to the face: it closes when the mouse goes into the room of the glow }
procedure TLightSvgGlowButton.CMHintShow(var Message: TCMHintShow);
begin
  Message.HintInfo.CursorRect:= FaceRect;
  inherited;
end;


procedure TLightSvgGlowButton.CMTextChanged(var Message: TMessage);
begin
  inherited;
  Invalidate;
end;


{ TControl clicks when the button is released anywhere in ClientRect, which holds the room of the glow too }
procedure TLightSvgGlowButton.WMLButtonUp(var Message: TWMLButtonUp);
begin
  if NOT FaceRect.Contains(SmallPointToPoint(Message.Pos))
  then ControlState:= ControlState - [csClicked];
  inherited;
end;


{-------------------------------------------------------------------------------------------------------------
   DRAWING
-------------------------------------------------------------------------------------------------------------}

procedure TLightSvgGlowButton.clearCache;
VAR ForLit, ForHot: Boolean;
begin
  for ForLit:= FALSE to TRUE do
    for ForHot:= FALSE to TRUE do
      begin
        FreeAndNil(FFaces [ForLit, ForHot]);
        FreeAndNil(FGlyphs[ForLit, ForHot]);
      end;
end;


{ The bitmaps are good for one size and one scale }
procedure TLightSvgGlowButton.checkCache;
begin
  if (FCacheSize.cx = Width) AND (FCacheSize.cy = Height) AND SameValue(FCacheScale, ScaleFactor) then EXIT;
  clearCache;
  FCacheSize := TSize.Create(Width, Height);
  FCacheScale:= ScaleFactor;
end;


function TLightSvgGlowButton.ink(ForHot: Boolean): TColor;
begin
  if ForHot
  then Result:= FHotInkColor
  else
    if FLit
    then Result:= FLitInkColor
    else Result:= FInkColor;
end;


{ Shadow, glow, frame and fill of one look, in this order }
function TLightSvgGlowButton.drawFace(ForLit, ForHot: Boolean): TBitmap;
VAR
  Layers: TLayers;
  Face, Inner, Soft, Edge: TMask;
  Box, InnerBox, ShadowBox: TRectF;
  Fill, Frame: TColor;
  Radius, Line, Glow: Single;
  i: Integer;
begin
  if ForHot
  then
    if ForLit
    then begin Fill:= FHotLitFillColor; Frame:= FHotLitFrameColor; end
    else begin Fill:= FHotFillColor;    Frame:= FHotFrameColor;    end
  else
    if ForLit
    then begin Fill:= FLitFillColor;    Frame:= FLitFrameColor;    end
    else begin Fill:= FFillColor;       Frame:= FFrameColor;       end;

  Radius:= FCornerRadius * ScaleFactor;
  Line  := ScaleValue(FFrameWidth);     { Whole pixels: a sharp line }
  Glow  := ScaleValue(FGlowSize);
  Box   := TRectF.Create(FaceRect);
  Layers:= TLayers.Create(Width, Height);
  Face  := TMask.Rounded(Width, Height, Box, Radius);

  if ForHot AND (Glow > 0) then
    begin
      { Glow and shadow are multiplied by this mask: they fade out at the bounds of the control, so nothing looks cut off there }
      Edge:= TMask.Rounded(Width, Height, TRectF.Create(ScaleFactor, ScaleFactor, Width - ScaleFactor, Height - ScaleFactor), Radius + Glow);
      Edge.Blur(ScaleFactor);

      ShadowBox:= Box;
      ShadowBox.Offset(0, ScaleValue(FShadowOffset));
      Soft:= TMask.Rounded(Width, Height, ShadowBox, Radius);
      Soft.Blur(Glow / 3);
      for i:= 0 to High(Soft.V) do
        Soft.V[i]:= Soft.V[i] * SHADOW_STRENGTH * Edge.V[i];
      Layers.Add(Soft, FShadowColor);

      Soft:= TMask.Rounded(Width, Height, Box, Radius);
      Soft.Blur(Glow / 2);
      for i:= 0 to High(Soft.V) do
        Soft.V[i]:= Min(1, Soft.V[i] * GLOW_STRENGTH) * Edge.V[i];
      Layers.Add(Soft, FGlowColor);
    end;

  if (Frame = clNone) OR (Line = 0)
  then
    begin
      if Fill <> clNone
      then Layers.Add(Face, Fill);
    end
  else
    begin
      InnerBox:= Box;
      InnerBox.Inflate(-Line, -Line);
      Inner:= TMask.Rounded(Width, Height, InnerBox, Radius - Line);
      if Fill = clNone then
        for i:= 0 to High(Face.V) do
          Face.V[i]:= Face.V[i] * (1 - Inner.V[i]);     { Only the line }
      Layers.Add(Face, Frame);
      if Fill <> clNone
      then Layers.Add(Inner, Fill);
    end;

  Result:= Layers.ToBitmap;
end;


procedure TLightSvgGlowButton.Paint;
VAR
  Side: Integer;
  Hot: Boolean;
  Room, TextArea: TRect;
  Text: string;
begin
  { # Face }
  Room:= FaceRect;
  if (Room.Width <= 0) OR (Room.Height <= 0) then EXIT;
  checkCache;
  Hot:= FMouseInside AND Enabled;
  if FFaces[FLit, Hot] = NIL
  then FFaces[FLit, Hot]:= drawFace(FLit, Hot);
  Canvas.Draw(0, 0, FFaces[FLit, Hot]);

  { # The two parts of the face }
  Room.Inflate(-ScaleValue(FFrameWidth), -ScaleValue(FFrameWidth));
  TextArea:= Room;
  if Caption <> ''
  then Room.Bottom:= Max(Room.Top, Room.Bottom - ScaleValue(FCaptionHeight));
  TextArea.Top:= Room.Bottom;

  { # Icon }
  Side:= ScaleValue(FGlyphSize);
  if (FSvgText <> '') AND (Side > 0) then
    begin
      if FGlyphs[FLit, Hot] = NIL
      then FGlyphs[FLit, Hot]:= RenderSvgGlyph(FImage, Side, ink(Hot));
      Canvas.Draw(Room.Left + (Room.Width - Side) DIV 2, Room.Top + (Room.Height - Side) DIV 2, FGlyphs[FLit, Hot]);
    end;

  { # Caption }
  if Caption <> '' then
    begin
      Text:= Caption;
      Canvas.Font:= Font;
      Canvas.Font.Color:= ink(Hot);
      Canvas.Brush.Style:= bsClear;
      Winapi.Windows.DrawText(Canvas.Handle, PChar(Text), Length(Text), TextArea, DT_CENTER OR DT_TOP OR DT_SINGLELINE OR DT_NOPREFIX);
    end;
end;


procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TLightSvgGlowButton]);
end;


end.
