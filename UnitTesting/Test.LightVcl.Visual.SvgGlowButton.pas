unit Test.LightVcl.Visual.SvgGlowButton;

{=============================================================================================================
   2026.12.29
   Unit tests for LightVcl.Visual.SvgGlowButton.pas
   The button is painted into a bitmap (WM_PAINT with a DC, as its parent does it) and the tests read the pixels.
   The expected colours are typed here as RGB numbers, as in the approved design; they are not read from the unit.
   Default button at 96 PPI: control 68 x 66, face (6, 6) - (62, 60), icon 24 x 24 at (22, 12), caption from y = 41 to 59.
   The form that hosts the buttons is never shown.

   Pictures: when the environment variable LIGHTSABER_TEST_PICTURES names an existing folder, Test_Picture writes
   "SvgGlowButton <PPI>.bmp" there: the four looks, one below the other. Without the variable it writes nothing.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.Types,
  Winapi.Windows,
  Winapi.Messages,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  LightCore.SvgShapes,
  LightVcl.Visual.SvgGlowButton;

type
  { Counts how often the button asks for a repaint }
  TCountingButton = class(TLightSvgGlowButton)
  public
    Repaints: Integer;
    procedure Invalidate; override;
  end;

  [TestFixture]
  TTestSvgGlowButton = class
  private
    FHost: TForm;
    FBtn: TCountingButton;
    FClicks: Integer;
    procedure countClick(Sender: TObject);
    function  newButton: TCountingButton;
    function  paintButton(Btn: TLightSvgGlowButton; Background: TColor): TBitmap;
    procedure checkLook(Lit, Hot: Boolean; Fill, Frame, Ink: TColor; CONST Look: string);
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    procedure Test_Look_NotLit;
    [Test]
    procedure Test_Look_Lit;
    [Test]
    procedure Test_Look_NotLitHot;
    [Test]
    procedure Test_Look_LitHot;
    [Test]
    procedure Test_Glow_OnlyWhileHotAndEndsAtTheBounds;
    [Test]
    [TestCase('100%', '96,6,62,60')]
    [TestCase('150%', '144,9,93,90')]
    [TestCase('200%', '192,12,124,120')]
    procedure Test_Scale_FaceFrameAndIcon(PPI, Reach, FaceRight, FaceBottom: Integer);
    [Test]
    procedure Test_Mouse_CountsOnlyOnTheFaceOfOverlappingButtons;
    [Test]
    procedure Test_Mouse_IconToCaptionNeedsNoRepaint;
    [Test]
    procedure Test_Click_OnIconAndCaption;
    [Test]
    procedure Test_Click_ReleasedInTheGlowRoomIsNone;
    [Test]
    procedure Test_Click_TwoFastPressesAreTwoClicks;
    [Test]
    procedure Test_Hint_CoversIconAndCaption;
    [Test]
    procedure Test_Disabled_NeverHot;
    [Test]
    procedure Test_SetFaceBounds_PlacesTheFace;
    [Test]
    procedure Test_SvgText_BadTextRaisesAndKeepsTheOldIcon;
    [Test]
    procedure Test_Color_ChangeReachesTheScreen;
    [Test]
    procedure Test_Streaming_DefaultsAreNotWritten;
    [Test]
    [TestCase('100%', '96')]
    [TestCase('150%', '144')]
    [TestCase('200%', '192')]
    procedure Test_Picture(PPI: Integer);
  end;

implementation

const
  { Three bars with three squares at the left. The top bar covers x 9 to 22, y 4 to 7 }
  SvgList = '<svg viewBox="0 0 24 24"><path fill-rule="evenodd" d="M9 4 L22 4 L22 7 L9 7 Z M9 10.5 L22 10.5 L22 13.5 L9 13.5 Z M9 17 L22 17 L22 20 L9 20 Z ' +
            'M2 3.5 L6.5 3.5 L6.5 8 L2 8 Z M2 10 L6.5 10 L6.5 14.5 L2 14.5 Z M2 16.5 L6.5 16.5 L6.5 21 L2 21 Z"/></svg>';
  { A folder with a star cut out }
  SvgFolder = '<svg viewBox="0 0 24 24"><path fill-rule="evenodd" d="M4 4 L10 4 L12 6 L20 6 C21.1 6 22 6.9 22 8 L22 18 C22 19.1 21.1 20 20 20 L4 20 C2.9 20 2 19.1 2 18 L2 6 C2 4.9 2.9 4 4 4 Z ' +
            'M12.00 8.30 L13.20 11.54 L16.66 11.69 L13.95 13.83 L14.88 17.16 L12.00 15.25 L9.12 17.16 L10.05 13.83 L7.34 11.69 L10.80 11.54 Z"/></svg>';


procedure TCountingButton.Invalidate;
begin
  Inc(Repaints);
  inherited;
end;


function hex(Color: TColor): string;
begin
  Result:= IntToHex(ColorToRGB(Color), 6);
end;


{ The largest difference of one colour channel }
function difference(C1, C2: TColor): Integer;
begin
  Result:= Abs(GetRValue(C1) - GetRValue(C2));
  if Abs(GetGValue(C1) - GetGValue(C2)) > Result then Result:= Abs(GetGValue(C1) - GetGValue(C2));
  if Abs(GetBValue(C1) - GetBValue(C2)) > Result then Result:= Abs(GetBValue(C1) - GetBValue(C2));
end;


procedure TTestSvgGlowButton.Setup;
begin
  FClicks:= 0;
  FHost:= TForm.CreateNew(NIL);
  FHost.SetBounds(0, 0, 300, 700);
  FBtn:= newButton;
end;


procedure TTestSvgGlowButton.TearDown;
begin
  FreeAndNil(FHost);     { Owns the buttons }
end;


procedure TTestSvgGlowButton.countClick(Sender: TObject);
begin
  Inc(FClicks);
end;


{ At 96 PPI, whatever the scale of the screen is }
function TTestSvgGlowButton.newButton: TCountingButton;
begin
  Result:= TCountingButton.Create(FHost);
  Result.Parent:= FHost;
  Result.ScaleForPPI(96);
  Result.Font.Name  := 'Segoe UI';
  Result.Font.Height:= -11;
  Result.SvgText    := SvgList;
  Result.Caption    := 'Tasks';
  Result.OnClick    := countClick;
end;


function TTestSvgGlowButton.paintButton(Btn: TLightSvgGlowButton; Background: TColor): TBitmap;
begin
  Result:= TBitmap.Create;
  Result.PixelFormat:= pf32bit;
  Result.SetSize(Btn.Width, Btn.Height);
  Result.Canvas.Brush.Color:= Background;
  Result.Canvas.FillRect(Rect(0, 0, Btn.Width, Btn.Height));
  Btn.Perform(WM_PAINT, WPARAM(Result.Canvas.Handle), 0);
end;


{ Fill, Frame = the background: nothing is drawn there }
procedure TTestSvgGlowButton.checkLook(Lit, Hot: Boolean; Fill, Frame, Ink: TColor; CONST Look: string);
const
  FILL_POINTS: array[0..4] of TPoint = ((X: 12; Y: 12), (X: 12; Y: 38), (X: 12; Y: 42), (X: 56; Y: 12), (X: 56; Y: 57));    { Beside the icon and beside the caption: one even colour }
var
  Bmp: TBitmap;
  P: TPoint;
  x, y, InkPixels: Integer;
begin
  FBtn.Lit:= Lit;
  if Hot
  then FBtn.Perform(CM_MOUSEENTER, 0, 0);
  Bmp:= paintButton(FBtn, RGB($18, $24, $3E));
  try
    for P in FILL_POINTS do
      Assert.AreEqual(hex(Fill), hex(Bmp.Canvas.Pixels[P.X, P.Y]), Look + ': fill at ' + IntToStr(P.X) + ',' + IntToStr(P.Y));
    Assert.AreEqual(hex(Frame), hex(Bmp.Canvas.Pixels[ 6, 33]), Look + ': frame at the left');
    Assert.AreEqual(hex(Frame), hex(Bmp.Canvas.Pixels[61, 33]), Look + ': frame at the right');
    Assert.AreEqual(hex(Frame), hex(Bmp.Canvas.Pixels[33,  6]), Look + ': frame at the top');
    Assert.AreEqual(hex(Frame), hex(Bmp.Canvas.Pixels[33, 59]), Look + ': frame at the bottom');
    Assert.AreEqual(hex(Ink),   hex(Bmp.Canvas.Pixels[37, 17]), Look + ': icon, the middle of the top bar');

    InkPixels:= 0;
    for y:= 41 to 58 do
      for x:= 7 to 60 do
        if difference(Bmp.Canvas.Pixels[x, y], Ink) < 40
        then Inc(InkPixels);
    Assert.IsTrue(InkPixels >= 15, Look + ': the caption has the ink colour, pixels: ' + IntToStr(InkPixels));
  finally
    FreeAndNil(Bmp);
  end;
end;


procedure TTestSvgGlowButton.Test_Look_NotLit;
begin
  checkLook(FALSE, FALSE, RGB($18, $24, $3E), RGB($18, $24, $3E), RGB($7F, $95, $BB), 'Not lit');
end;


procedure TTestSvgGlowButton.Test_Look_Lit;
begin
  checkLook(TRUE, FALSE, RGB($1F, $4A, $86), RGB($4A, $90, $E2), RGB($FF, $FF, $FF), 'Lit');
end;


procedure TTestSvgGlowButton.Test_Look_NotLitHot;
begin
  checkLook(FALSE, TRUE, RGB($2F, $69, $B6), RGB($8C, $C0, $FF), RGB($FF, $FF, $FF), 'Not lit, mouse');
end;


procedure TTestSvgGlowButton.Test_Look_LitHot;
begin
  checkLook(TRUE, TRUE, RGB($36, $76, $CB), RGB($D4, $E7, $FF), RGB($FF, $FF, $FF), 'Lit, mouse');
end;


procedure TTestSvgGlowButton.Test_Glow_OnlyWhileHotAndEndsAtTheBounds;
var
  Bmp: TBitmap;
  i, Worst: Integer;

  procedure look(x, y: Integer);
  begin
    if difference(Bmp.Canvas.Pixels[x, y], clWhite) > Worst
    then Worst:= difference(Bmp.Canvas.Pixels[x, y], clWhite);
  end;

begin
  { # No mouse: the room of the glow is empty }
  FBtn.Lit:= TRUE;
  Bmp:= paintButton(FBtn, clWhite);
  try
    Assert.AreEqual('FFFFFF', hex(Bmp.Canvas.Pixels[ 5, 33]), 'Left of the face, no mouse');
    Assert.AreEqual('FFFFFF', hex(Bmp.Canvas.Pixels[33, 60]), 'Below the face, no mouse');
  finally
    FreeAndNil(Bmp);
  end;

  { # Mouse: a glow beside the face, nearly nothing on the outermost pixels, so no edge is visible }
  FBtn.Perform(CM_MOUSEENTER, 0, 0);
  Bmp:= paintButton(FBtn, clWhite);
  try
    Assert.IsTrue(difference(Bmp.Canvas.Pixels[5, 33], clWhite) > 60, 'Left of the face, mouse: ' + hex(Bmp.Canvas.Pixels[5, 33]));
    Assert.IsTrue(GetBValue(Bmp.Canvas.Pixels[5, 33]) > GetRValue(Bmp.Canvas.Pixels[5, 33]) + 40, 'The glow is blue: ' + hex(Bmp.Canvas.Pixels[5, 33]));
    Worst:= 0;
    for i:= 0 to 67 do
      begin
        look(i, 0);
        look(i, 65);
      end;
    for i:= 0 to 65 do
      begin
        look(0, i);
        look(67, i);
      end;
    Assert.IsTrue(Worst <= 12, 'The outermost pixels, on white: ' + IntToStr(Worst));
  finally
    FreeAndNil(Bmp);
  end;

  { # Mouse gone: as before }
  FBtn.Perform(CM_MOUSELEAVE, 0, 0);
  Bmp:= paintButton(FBtn, clWhite);
  try
    Assert.AreEqual('FFFFFF', hex(Bmp.Canvas.Pixels[5, 33]), 'Left of the face, the mouse has left');
  finally
    FreeAndNil(Bmp);
  end;
end;


procedure TTestSvgGlowButton.Test_Scale_FaceFrameAndIcon(PPI, Reach, FaceRight, FaceBottom: Integer);
var
  Bmp: TBitmap;
  IconX, IconY, MiddleY: Integer;
begin
  FBtn.ScaleForPPI(PPI);
  Assert.AreEqual(Reach,      FBtn.FaceRect.Left,   'Left');
  Assert.AreEqual(Reach,      FBtn.FaceRect.Top,    'Top');
  Assert.AreEqual(FaceRight,  FBtn.FaceRect.Right,  'Right');
  Assert.AreEqual(FaceBottom, FBtn.FaceRect.Bottom, 'Bottom');

  FBtn.Lit:= TRUE;
  Bmp:= paintButton(FBtn, clBlack);
  try
    MiddleY:= MulDiv(33, PPI, 96);
    Assert.AreEqual('000000', hex(Bmp.Canvas.Pixels[Reach - 1,     MiddleY]), 'Outside, left');
    Assert.AreEqual('E2904A', hex(Bmp.Canvas.Pixels[Reach,         MiddleY]), 'Frame, left');        { TColor: blue first }
    Assert.AreEqual('E2904A', hex(Bmp.Canvas.Pixels[FaceRight - 1, MiddleY]), 'Frame, right');
    Assert.AreEqual('000000', hex(Bmp.Canvas.Pixels[FaceRight,     MiddleY]), 'Outside, right');
    { The middle of the top bar of the icon }
    IconX:= MulDiv(375, PPI, 960);
    IconY:= MulDiv(175, PPI, 960);
    Assert.AreEqual('FFFFFF', hex(Bmp.Canvas.Pixels[IconX, IconY]), 'Icon');
  finally
    FreeAndNil(Bmp);
  end;
end;


{ Two faces with a gap of 3 pixels: the bounds overlap by 9, so each control lies over a part of the face of the other }
procedure TTestSvgGlowButton.Test_Mouse_CountsOnlyOnTheFaceOfOverlappingButtons;
var Below: TCountingButton;
begin
  Below:= newButton;
  FBtn .SetFaceBounds(Rect(14, 14, 70,  68));
  Below.SetFaceBounds(Rect(14, 71, 70, 125));
  Assert.IsTrue(Below.Top < 68, 'The bounds of the second button must reach over the first face');
  Assert.IsTrue(FBtn.BoundsRect.Bottom > 71, 'The bounds of the first button must reach over the second face');

  Assert.IsTrue(FHost.ControlAtPos(Point(40, 67), FALSE) = FBtn,  'Last line of the first face');
  Assert.IsTrue(FHost.ControlAtPos(Point(40, 71), FALSE) = Below, 'First line of the second face');
  Assert.IsTrue(FHost.ControlAtPos(Point(40, 69), FALSE) = NIL,   'Between the faces');
  Assert.IsTrue(FHost.ControlAtPos(Point(12, 40), FALSE) = NIL,   'Left of the first face, in the room of the glow');
end;


procedure TTestSvgGlowButton.Test_Mouse_IconToCaptionNeedsNoRepaint;
var y: Integer;
begin
  FBtn.Repaints:= 0;
  FBtn.Perform(CM_MOUSEENTER, 0, 0);
  Assert.AreEqual(1, FBtn.Repaints, 'The mouse comes: one repaint');

  { The VCL sends enter and leave when ControlAtPos gives another control }
  for y:= 6 to 59 do
    begin
      Assert.IsTrue(FHost.ControlAtPos(Point(34, y), FALSE) = FBtn, 'The same control at line ' + IntToStr(y));
      FBtn.Perform(WM_MOUSEMOVE, 0, MakeLParam(34, y));
    end;
  Assert.AreEqual(1, FBtn.Repaints, 'From the icon to the caption: no repaint');

  FBtn.Perform(CM_MOUSELEAVE, 0, 0);
  Assert.AreEqual(2, FBtn.Repaints, 'The mouse goes: one repaint');
end;


procedure TTestSvgGlowButton.Test_Click_OnIconAndCaption;
begin
  { Sent to the form, which finds the control }
  FHost.Perform(WM_LBUTTONDOWN, MK_LBUTTON, MakeLParam(34, 24));
  FHost.Perform(WM_LBUTTONUP,   0,          MakeLParam(34, 24));
  Assert.AreEqual(1, FClicks, 'Icon');
  FHost.Perform(WM_LBUTTONDOWN, MK_LBUTTON, MakeLParam(34, 50));
  FHost.Perform(WM_LBUTTONUP,   0,          MakeLParam(34, 50));
  Assert.AreEqual(2, FClicks, 'Caption');
  FHost.Perform(WM_LBUTTONDOWN, MK_LBUTTON, MakeLParam(2, 33));
  FHost.Perform(WM_LBUTTONUP,   0,          MakeLParam(2, 33));
  Assert.AreEqual(2, FClicks, 'The room of the glow is not the button');
end;


procedure TTestSvgGlowButton.Test_Click_ReleasedInTheGlowRoomIsNone;
begin
  FBtn.Perform(WM_LBUTTONDOWN, MK_LBUTTON, MakeLParam(34, 24));
  FBtn.Perform(WM_LBUTTONUP,   0,          MakeLParam(2, 24));
  Assert.AreEqual(0, FClicks, 'Released beside the face');
  FBtn.Perform(WM_LBUTTONUP,   0,          MakeLParam(34, 24));
  Assert.AreEqual(0, FClicks, 'The press is over');
  FBtn.Perform(WM_LBUTTONDOWN, MK_LBUTTON, MakeLParam(34, 24));
  FBtn.Perform(WM_LBUTTONUP,   0,          MakeLParam(34, 50));
  Assert.AreEqual(1, FClicks, 'Pressed on the icon, released on the caption');
end;


procedure TTestSvgGlowButton.Test_Click_TwoFastPressesAreTwoClicks;
begin
  FBtn.Perform(WM_LBUTTONDOWN,   MK_LBUTTON, MakeLParam(34, 24));
  FBtn.Perform(WM_LBUTTONUP,     0,          MakeLParam(34, 24));
  FBtn.Perform(WM_LBUTTONDBLCLK, MK_LBUTTON, MakeLParam(34, 24));
  FBtn.Perform(WM_LBUTTONUP,     0,          MakeLParam(34, 24));
  Assert.AreEqual(2, FClicks);
end;


procedure TTestSvgGlowButton.Test_Hint_CoversIconAndCaption;
var Info: Vcl.Controls.THintInfo;
begin
  Info:= Default(Vcl.Controls.THintInfo);
  Info.HintControl:= FBtn;
  Info.CursorRect := FBtn.ClientRect;     { As TApplication.ActivateHint fills it }
  Assert.AreEqual(0, Integer(FBtn.Perform(CM_HINTSHOW, 0, LPARAM(@Info))), '0: the hint may show');
  Assert.IsTrue (Info.CursorRect.Contains(Point(34, 24)), 'Icon');
  Assert.IsTrue (Info.CursorRect.Contains(Point(34, 50)), 'Caption');
  Assert.IsFalse(Info.CursorRect.Contains(Point( 2, 24)), 'The room of the glow');
end;


procedure TTestSvgGlowButton.Test_Disabled_NeverHot;
var Bmp: TBitmap;
begin
  FBtn.Lit:= TRUE;
  FBtn.Enabled:= FALSE;
  FBtn.Perform(CM_MOUSEENTER, 0, 0);
  Bmp:= paintButton(FBtn, clBlack);
  try
    Assert.AreEqual(hex(RGB($1F, $4A, $86)), hex(Bmp.Canvas.Pixels[12, 12]));
  finally
    FreeAndNil(Bmp);
  end;
end;


procedure TTestSvgGlowButton.Test_SetFaceBounds_PlacesTheFace;
begin
  FBtn.ScaleForPPI(144);
  FBtn.SetFaceBounds(Rect(21, 30, 105, 111));
  Assert.AreEqual(12,  FBtn.Left,   'Left');
  Assert.AreEqual(21,  FBtn.Top,    'Top');
  Assert.AreEqual(102, FBtn.Width,  'Width');
  Assert.AreEqual(99,  FBtn.Height, 'Height');
end;


procedure TTestSvgGlowButton.Test_SvgText_BadTextRaisesAndKeepsTheOldIcon;
var Bmp: TBitmap;
begin
  Assert.WillRaise(
    procedure
    begin
      FBtn.SvgText:= 'no svg';
    end, ESvgError);
  Assert.AreEqual(SvgList, FBtn.SvgText);
  Bmp:= paintButton(FBtn, clBlack);
  try
    Assert.AreEqual(hex(RGB($7F, $95, $BB)), hex(Bmp.Canvas.Pixels[37, 17]), 'The old icon');
  finally
    FreeAndNil(Bmp);
  end;
end;


{ After the first paint the bitmaps are ready: a new colour must replace them }
procedure TTestSvgGlowButton.Test_Color_ChangeReachesTheScreen;
var Bmp: TBitmap;
begin
  FBtn.Lit:= TRUE;
  Bmp:= paintButton(FBtn, clBlack);
  FreeAndNil(Bmp);
  FBtn.LitFillColor:= RGB(10, 20, 30);
  FBtn.LitInkColor := RGB(200, 100, 50);
  Bmp:= paintButton(FBtn, clBlack);
  try
    Assert.AreEqual(hex(RGB(10, 20, 30)),   hex(Bmp.Canvas.Pixels[12, 12]), 'Fill');
    Assert.AreEqual(hex(RGB(200, 100, 50)), hex(Bmp.Canvas.Pixels[37, 17]), 'Icon');
  finally
    FreeAndNil(Bmp);
  end;
end;


{ A property whose "default" differs from the value that Create gives would be lost in a DFM }
procedure TTestSvgGlowButton.Test_Streaming_DefaultsAreNotWritten;
var
  Btn: TLightSvgGlowButton;
  Binary: TMemoryStream;
  Text: TStringStream;
begin
  Btn:= TLightSvgGlowButton.Create(NIL);
  Binary:= TMemoryStream.Create;
  Text:= TStringStream.Create;
  try
    Binary.WriteComponent(Btn);
    Binary.Position:= 0;
    ObjectBinaryToText(Binary, Text);
    Assert.Contains(Text.DataString, 'TLightSvgGlowButton');
    Assert.DoesNotContain(Text.DataString, 'FillColor');
    Assert.DoesNotContain(Text.DataString, 'FrameColor');
    Assert.DoesNotContain(Text.DataString, 'InkColor');
    Assert.DoesNotContain(Text.DataString, 'GlowColor');
    Assert.DoesNotContain(Text.DataString, 'ShadowColor');
    Assert.DoesNotContain(Text.DataString, 'CornerRadius');
    Assert.DoesNotContain(Text.DataString, 'FrameWidth');
    Assert.DoesNotContain(Text.DataString, 'GlyphSize');
    Assert.DoesNotContain(Text.DataString, 'CaptionHeight');
    Assert.DoesNotContain(Text.DataString, 'GlowSize');
    Assert.DoesNotContain(Text.DataString, 'ShadowOffset');
    Assert.DoesNotContain(Text.DataString, 'Lit =');
  finally
    FreeAndNil(Text);
    FreeAndNil(Binary);
    FreeAndNil(Btn);
  end;
end;


{ From top to bottom: lit + mouse, lit, mouse, none }
procedure TTestSvgGlowButton.Test_Picture(PPI: Integer);
var
  Sheet: TBitmap;
  Btn: TCountingButton;
  i, Saved, Different: Integer;
  Fills: array[0..3] of TColor;
  Folder: string;
begin
  Sheet:= TBitmap.Create;
  try
    Sheet.PixelFormat:= pf24bit;
    Sheet.SetSize(MulDiv(84, PPI, 96), MulDiv(260, PPI, 96));
    Sheet.Canvas.Brush.Color:= RGB($18, $24, $3E);
    Sheet.Canvas.FillRect(Rect(0, 0, Sheet.Width, Sheet.Height));

    for i:= 0 to 3 do
      begin
        Btn:= newButton;
        Btn.ScaleForPPI(PPI);
        Btn.Lit:= i < 2;
        if Btn.Lit then
          begin
            Btn.SvgText:= SvgFolder;
            Btn.Caption:= 'Projects';
          end;
        if NOT Odd(i)
        then Btn.Perform(CM_MOUSEENTER, 0, 0);
        Btn.SetFaceBounds(Bounds(MulDiv(14, PPI, 96), MulDiv(14 + 60 * i, PPI, 96), MulDiv(56, PPI, 96), MulDiv(54, PPI, 96)));

        { Painted in its place, as the parent does it }
        Saved:= SaveDC(Sheet.Canvas.Handle);
        MoveWindowOrg(Sheet.Canvas.Handle, Btn.Left, Btn.Top);
        Btn.Perform(WM_PAINT, WPARAM(Sheet.Canvas.Handle), 0);
        RestoreDC(Sheet.Canvas.Handle, Saved);
        Fills[i]:= Sheet.Canvas.Pixels[MulDiv(20, PPI, 96), MulDiv(20 + 60 * i, PPI, 96)];
      end;

    Different:= 0;
    for i:= 1 to 3 do
      if difference(Fills[0], Fills[i]) > 5
      then Inc(Different);
    Assert.AreEqual(3, Different, 'Lit with the mouse differs from the three other looks');
    Assert.IsTrue(difference(Fills[1], Fills[2]) > 20, 'Lit differs from not lit with the mouse');

    Folder:= System.SysUtils.GetEnvironmentVariable('LIGHTSABER_TEST_PICTURES');
    if (Folder <> '') AND DirectoryExists(Folder)
    then Sheet.SaveToFile(IncludeTrailingPathDelimiter(Folder) + 'SvgGlowButton ' + IntToStr(PPI) + '.bmp');
  finally
    FreeAndNil(Sheet);
  end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestSvgGlowButton);

end.
