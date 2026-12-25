unit Test.LightVcl.Visual.RadioButton;

{=============================================================================================================
   2026.12.13
   Unit tests for LightVcl.Visual.RadioButton.pas
   Tests the TLightRadioButton component - an auto-resizing radio button.
   No form is shown.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.Types,   { TList.Remove is inline and needs it (H2443) }
  Winapi.Windows,
  Vcl.Forms,
  Vcl.StdCtrls;

type
  [TestFixture]
  TTestLightRadioButton = class
  private
    FTestForm: TForm;
    FStyleBefore: string;   { The VCL style that was active when a skin test started. TearDown puts it back }
    function newAutoSizeRadio(const aCaption: string): TRadioButton;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    { HiDPI: T102b - the same check as T102 of TLightCheckBox: at 150 % and 200 % the auto width must leave room for the round box and the whole caption }
    [Test]
    [TestCase('100 percent', '96')]
    [TestCase('150 percent', '144')]
    [TestCase('200 percent', '192')]
    procedure TestHiDpi_AutoWidthFitsGlyphAndText(PPI: Integer);

    { T169: with a bigger font the height stayed, so g and p lost their last pixels }
    [Test]
    procedure TestFontChange_WithAutoSize_HeightFitsText;

    { Live skin change: T146 - after TStyleManager.SetStyle the auto width kept the glyph of the old style, so the end of the caption was cut }
    [Test]
    procedure TestLiveSkinChange_AutoWidthFollowsSkin;

    [Test]
    procedure TestLiveSkinChange_FormWithoutHandle;

    { Custom skin: T147 - under a skin the radio button is painted with the CHECKBOX glyph, so the auto width must leave room for that glyph }
    [Test]
    procedure TestCustomSkin_AutoWidthFitsCheckboxGlyph;

    { T150: a control with its own StyleName was measured with the global style, so the end of the caption was cut }
    [Test]
    procedure TestOwnStyleName_AutoWidthFollowsOwnStyle;
  end;

implementation

uses
  Vcl.Controls,
  Vcl.Graphics,
  Vcl.Themes,
  Vcl.Styles,   { Registers the .vsf style class: without it TStyleManager cannot load a .vsf file }
  LightVcl.Visual.RadioButton;

type
  TCustomFormAccess = class(TCustomForm);   { Opens the protected PopupChildren }

  { A form that is not a popup child of the main form. Why: the comment of TUnownedForm in Test.LightVcl.Visual.CheckBox.pas }
  TUnownedForm = class(TForm)
  protected
    procedure CreateParams(var Params: TCreateParams); override;
  end;

procedure TUnownedForm.CreateParams(var Params: TCreateParams);
begin
  inherited CreateParams(Params);
  if Assigned(Application.MainForm)
  then TCustomFormAccess(Application.MainForm).PopupChildren.Remove(Self);
  Params.WndParent:= 0;
end;

CONST
  { A skin whose radio glyph is 3 px wider than the one of the Windows style at 96 DPI (measured, T146) }
  TestSkinRelPath = 'Demo\VCL\Template App 3 Full\System\Skins\Light AmethystKamri.vsf';
  { A skin whose radio glyph is 1 px narrower than its checkbox glyph at 96 DPI: 15 against 16 px (measured, T147) }
  CyanDuskRelPath = 'Demo\VCL\Template App 3 Full\System\Skins\CyanDusk.vsf';


{ Walks up from the EXE until it finds the skin, so the test works whatever output folder the compiler used.
  Also tries LightSaber\<path>, for a test EXE of another project under C:\Projects\. }
function findSkin(const RelPath: string): string;
var
  Folder: string;
  i: Integer;
begin
  Folder:= ExtractFilePath(ParamStr(0));
  for i:= 0 to 6 do
  begin
    if FileExists(Folder + RelPath)
    then EXIT(Folder + RelPath);
    if FileExists(Folder + 'LightSaber\' + RelPath)
    then EXIT(Folder + 'LightSaber\' + RelPath);
    Folder:= ExtractFilePath(ExcludeTrailingPathDelimiter(Folder));
    if Folder = '' then BREAK;
  end;
  Result:= '';
end;


{ Makes the skin the active VCL style.
  A style that is already registered cannot be loaded a second time (LoadFromFile raises), so TrySetStyle comes first:
  the fixture of TLightCheckBox in the same EXE loads the same skin. }
procedure activateSkin(const RelPath: string);
var
  FileName: string;
  Info: TStyleInfo;
begin
  FileName:= findSkin(RelPath);
  Assert.IsTrue(FileName <> '', 'Test asset not found: ' + RelPath);
  Assert.IsTrue(TStyleManager.IsValidStyle(FileName, Info), 'The test skin is not a valid .vsf: ' + FileName);

  if NOT TStyleManager.TrySetStyle(Info.Name, FALSE) then
  begin
    TStyleManager.LoadFromFile(FileName);
    TStyleManager.SetStyle(Info.Name);
  end;
  Assert.AreEqual(Info.Name, TStyleManager.ActiveStyle.Name, 'Precondition: the test skin must be the active style');
end;


procedure activateTestSkin;
begin
  activateSkin(TestSkinRelPath);
end;


{ A switch from a skin to the Windows style queues FreeControlHooks with TThread.ForceQueue (Vcl.Styles.pas:3678).
  An application runs that queue in its message loop; a console test runner never does, so FastMM reports the queued call as a leak.
  CheckSynchronize runs it here. }
procedure setStyleAndRunQueue(const StyleName: string);
begin
  if TStyleManager.ActiveStyle.Name <> StyleName then
  begin
    TStyleManager.SetStyle(StyleName);
    CheckSynchronize;
  end;
end;


procedure activateSystemStyle;
begin
  setStyleAndRunQueue(TStyleManager.SystemStyleName);
end;


procedure TTestLightRadioButton.Setup;
begin
  FTestForm:= NIL;
  FStyleBefore:= TStyleManager.ActiveStyle.Name;
end;


procedure TTestLightRadioButton.TearDown;
begin
  FreeAndNil(FTestForm);   { Frees the radio button too }
  setStyleAndRunQueue(FStyleBefore);
end;


function TTestLightRadioButton.newAutoSizeRadio(const aCaption: string): TRadioButton;
var
  Radio: TLightRadioButton;
begin
  Radio:= TLightRadioButton.Create(FTestForm);
  Radio.Parent:= FTestForm;
  Radio.Caption:= aCaption;
  Radio.AutoSize:= TRUE;
  Result:= Radio;
end;


{ The form is scaled with ScaleForPPI, as VCL does when it moves to a monitor with another scale. Never shown.
  The reference for the round box is NOT the routine the control uses (StyleServices.GetElementSize):
  it is the Windows metric of a check mark at that DPI, SM_CXMENUCHECK, asked through GetSystemMetricsForDpi.
  The text width is measured on a canvas of our own with the scaled font (Font.Height is in pixels, so the DC's own DPI does not matter). }
procedure TTestLightRadioButton.TestHiDpi_AutoWidthFitsGlyphAndText(PPI: Integer);
var
  Radio: TLightRadioButton;
  BMP: TBitmap;
  TextW, GlyphW, Need: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  Radio:= TLightRadioButton.Create(FTestForm);
  Radio.Parent:= FTestForm;
  Radio.Caption:= 'Show this article on the front page';
  Radio.AutoSize:= TRUE;

  FTestForm.ScaleForPPI(PPI);
  Assert.AreEqual(PPI, Radio.Font.PixelsPerInch, 'Precondition: ScaleForPPI must scale the font of the radio button');

  BMP:= TBitmap.Create;
  try
    BMP.Canvas.Font:= Radio.Font;
    TextW:= BMP.Canvas.TextWidth(Radio.Caption);
  finally
    FreeAndNil(BMP);
  end;
  GlyphW:= GetSystemMetricsForDpi(SM_CXMENUCHECK, PPI);
  Need:= TextW + GlyphW;

  Assert.IsTrue(Radio.Width >= Need,
     Format('At %d PPI the width is %d px, but text %d + round box %d = %d px', [PPI, Radio.Width, TextW, GlyphW, Need]));
end;


{ The text height is measured on a canvas of our own }
procedure TTestLightRadioButton.TestFontChange_WithAutoSize_HeightFitsText;
var
  Radio: TRadioButton;
  BMP: TBitmap;
  OldHeight, Need: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Font.Name:= 'Segoe UI';
  FTestForm.Font.Size:= 9;
  Radio:= newAutoSizeRadio('Wrap long paragraphs');
  OldHeight:= Radio.Height;

  FTestForm.Font.Size:= 12;    { The control takes the font of the form }
  BMP:= TBitmap.Create;
  try
    BMP.Canvas.Font:= Radio.Font;
    Need:= BMP.Canvas.TextHeight('gp');
  finally
    FreeAndNil(BMP);
  end;
  Assert.IsTrue(Need > OldHeight, 'Precondition: the new font does not fit the old height');
  Assert.IsTrue(Radio.Height >= Need, 'The height is ' + IntToStr(Radio.Height) + ' px, the text needs ' + IntToStr(Need) + ' px');
end;


{ Live skin change }

{ T146. The form is hidden, so TStyleManager.SetStyle SENDS it the style message (Vcl.Themes.pas:6139) and the
  resize happens before SetStyle returns. A visible form would get it by PostMessage, in a message loop that a console runner does not run.
  The reference is a control created under the new style, so it measures the glyph of that style from the start. }
procedure TTestLightRadioButton.TestLiveSkinChange_AutoWidthFollowsSkin;
CONST
  Caption = 'Do it';
var
  Live, Ref: TRadioButton;
  SystemWidth: Integer;
begin
  activateSystemStyle;
  FTestForm:= TUnownedForm.CreateNew(NIL);
  FTestForm.HandleNeeded;
  Live:= newAutoSizeRadio(Caption);
  SystemWidth:= Live.Width;

  activateTestSkin;
  Ref:= newAutoSizeRadio(Caption);
  Assert.AreNotEqual(SystemWidth, Ref.Width, 'Precondition: under the test skin the auto width must differ from the Windows style, or this test proves nothing');
  Assert.AreEqual(Ref.Width, Live.Width, 'After a live skin change the auto width must follow the glyph of the new skin');

  { And back to the Windows style. The style message made the hidden form recreate its window (Vcl.Forms.pas:6571), and a hidden form gets no new one by itself }
  FTestForm.HandleNeeded;
  activateSystemStyle;
  Assert.AreEqual(SystemWidth, Live.Width, 'After the switch back to the Windows style the auto width must be the Windows one again');
end;


{ T146. SetStyle skips a form that has no window handle (Vcl.Themes.pas:6135), so the control gets no style message.
  Its window is created later, under the new style: the width must be measured again then. }
procedure TTestLightRadioButton.TestLiveSkinChange_FormWithoutHandle;
CONST
  Caption = 'Do it';
var
  Live, Ref: TRadioButton;
  SystemWidth: Integer;
begin
  activateSystemStyle;
  FTestForm:= TUnownedForm.CreateNew(NIL);
  Live:= newAutoSizeRadio(Caption);
  SystemWidth:= Live.Width;
  Assert.IsFalse(FTestForm.HandleAllocated, 'Precondition: the form must have no window handle');

  activateTestSkin;
  Assert.IsFalse(FTestForm.HandleAllocated, 'Precondition: SetStyle must not create the window of the form');
  Live.HandleNeeded;   { Creates the window of the form too }

  Ref:= newAutoSizeRadio(Caption);
  Assert.AreNotEqual(SystemWidth, Ref.Width, 'Precondition: under the test skin the auto width must differ from the Windows style, or this test proves nothing');
  Assert.AreEqual(Ref.Width, Live.Width, 'A control whose window is created after a skin change must measure the glyph of the new skin');
end;


{ Custom skin }

{ T147. Under a custom style TRadioButtonStyleHook paints with TCheckBoxStyleHook.Paint (Vcl.StdCtrls.pas:12060), which
  draws the CHECKBOX glyph tbCheckBoxCheckedNormal (line 12093), starts the text 3 px after it (lines 12089, 12124)
  and draws the focus rectangle 1 px wider than the text on each side (InflateRect, line 12145).
  So the control needs: checkbox glyph + 3 + text width + 1.
  The glyph width is asked from the style with the same call as Paint; the text width is measured on a canvas of our own.
  96 DPI only: at 144 and 192 DPI the gap of the control grows with the DPI and hides the 1-2 px difference (C:\Projects\LightSaber\ToDo\Done\T147 - Radio glyph width under a skin\Findings.md). }
procedure TTestLightRadioButton.TestCustomSkin_AutoWidthFitsCheckboxGlyph;
CONST
  Caption = 'Show this article on the front page';
  PPI = 96;
var
  Radio: TRadioButton;
  DC: HDC;
  CheckSize, RadioSize: TSize;
  BMP: TBitmap;
  TextW, Need: Integer;
begin
  activateSkin(CyanDuskRelPath);

  DC:= CreateCompatibleDC(0);
  try
    Assert.IsTrue(StyleServices.GetElementSize(DC, StyleServices.GetElementDetails(tbCheckBoxCheckedNormal), Rect(0, 0, 20, 20), esActual, CheckSize, PPI), 'Precondition: the skin must report the size of its checkbox glyph');
    Assert.IsTrue(StyleServices.GetElementSize(DC, StyleServices.GetElementDetails(tbRadioButtonUncheckedNormal), esActual, RadioSize, PPI), 'Precondition: the skin must report the size of its radio glyph');
  finally
    DeleteDC(DC);
  end;
  Assert.IsTrue(RadioSize.cx < CheckSize.cx, 'Precondition: under the test skin the radio glyph must be narrower than the checkbox glyph, or this test proves nothing');

  FTestForm:= TForm.CreateNew(NIL);
  Radio:= newAutoSizeRadio(Caption);
  FTestForm.ScaleForPPI(PPI);
  Assert.AreEqual(PPI, Radio.Font.PixelsPerInch, 'Precondition: the radio button must be at 96 PPI');

  BMP:= TBitmap.Create;
  try
    BMP.Canvas.Font:= Radio.Font;
    TextW:= BMP.Canvas.TextWidth(Radio.Caption);
  finally
    FreeAndNil(BMP);
  end;
  Need:= CheckSize.cx + 3 + TextW + 1;

  Assert.IsTrue(Radio.Width >= Need,
     'Under a skin the width is ' + IntToStr(Radio.Width) + ' px, but checkbox glyph ' + IntToStr(CheckSize.cx) + ' + 3 + text ' + IntToStr(TextW) + ' + 1 = ' + IntToStr(Need) + ' px');
end;


{ T150. The same check as in Test.LightVcl.Visual.CheckBox.pas }
procedure TTestLightRadioButton.TestOwnStyleName_AutoWidthFollowsOwnStyle;
CONST
  Caption = 'Do it';
var
  Radio: TRadioButton;
  SkinWidth, SystemWidth: Integer;
begin
  activateSystemStyle;
  FTestForm:= TUnownedForm.CreateNew(NIL);
  FTestForm.HandleNeeded;
  Radio:= newAutoSizeRadio(Caption);
  SystemWidth:= Radio.Width;

  activateTestSkin;
  SkinWidth:= Radio.Width;
  Assert.IsTrue(SystemWidth < SkinWidth, 'Precondition: the glyph of the skin must be wider than the one of Windows, or this test proves nothing');

  Radio.HandleNeeded;      { Why: the same test in Test.LightVcl.Visual.CheckBox.pas }
  Radio.StyleName:= TStyleManager.SystemStyleName;
  Assert.AreEqual(TStyleManager.SystemStyleName, StyleServices(Radio).Name, 'Precondition: the control is painted with its own style');
  Assert.AreEqual(SystemWidth, Radio.Width, 'The auto width must follow the glyph of the own style');

  Radio.StyleName:= '';
  Assert.AreEqual(SkinWidth, Radio.Width,'Without its own style the control has the width of the global style again');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLightRadioButton);

end.
