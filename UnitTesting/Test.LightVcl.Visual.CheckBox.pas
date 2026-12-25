unit Test.LightVcl.Visual.CheckBox;

{=============================================================================================================
   2026.10.08
   Unit tests for LightVcl.Visual.CheckBox.pas
   Tests the TLightCheckBox component - an auto-resizing checkbox.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  System.Types,   { TList.Remove is inline and needs it (H2443) }
  Winapi.Windows,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.StdCtrls,
  Vcl.ComCtrls;

type
  [TestFixture]
  TTesTLightCheckBox = class
  private
    FTestForm: TForm;
    FCheckBox: TCheckBox;  { Will be created as TLightCheckBox }
    FPageControl: TPageControl;
    FTabSheet1: TTabSheet;
    FTabSheet2: TTabSheet;
    FStyleBefore: string;   { The VCL style that was active when a skin test started. TearDown puts it back }
    procedure CleanupControls;
    function  newAutoSizeBox(const aCaption: string): TCheckBox;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Constructor Tests }
    [Test]
    procedure TestCreate_AutoSizeDefaultFalse;

    [Test]
    procedure TestCreate_ValidOwner;

    { AutoSize Property Tests }
    [Test]
    procedure TestAutoSize_SetTrue_AdjustsWidth;

    [Test]
    procedure TestAutoSize_SetFalse_NoAdjustment;

    [Test]
    procedure TestAutoSize_SetSameValue_NoChange;

    { Width Calculation Tests }
    [Test]
    procedure TestWidth_ShortCaption;

    [Test]
    procedure TestWidth_LongCaption;

    [Test]
    procedure TestWidth_EmptyCaption;

    [Test]
    procedure TestWidth_CaptionChange_WidthAdjusts;

    { Font Change Tests }
    [Test]
    procedure TestFontChange_WithAutoSize_AdjustsWidth;

    [Test]
    procedure TestFontChange_WithoutAutoSize_NoWidthChange;

    { T169: with a bigger font the height stayed, so g and p lost their last pixels }
    [Test]
    procedure TestFontChange_WithAutoSize_HeightFitsText;
    [Test]
    procedure TestFontChange_WithoutAutoSize_NoHeightChange;
    [Test]
    procedure TestHeight_TallerThanText_Stays;
    [Test]
    procedure TestHeight_ScaleAndBack_Stays;

    { PageControl Inactive Tab Tests }
    [Test]
    procedure TestPageControl_InactiveTab_StillWorks;

    { Loaded Tests }
    [Test]
    procedure TestLoaded_TriggersAdjustBounds;

    { HiDPI: T102 - at 150 % and 200 % the auto width left too little room for the check box, so the end of the caption was cut }
    [Test]
    [TestCase('100 percent', '96')]
    [TestCase('150 percent', '144')]
    [TestCase('200 percent', '192')]
    procedure TestHiDpi_AutoWidthFitsGlyphAndText(PPI: Integer);

    { Live skin change: T146 - after TStyleManager.SetStyle the auto width kept the glyph of the old style, so the end of the caption was cut }
    [Test]
    procedure TestLiveSkinChange_AutoWidthFollowsSkin;

    [Test]
    procedure TestLiveSkinChange_FormWithoutHandle;

    { T150: a control with its own StyleName was measured with the global style, so the end of the caption was cut }
    [Test]
    procedure TestOwnStyleName_AutoWidthFollowsOwnStyle;
  end;

implementation

uses
  Vcl.Graphics,
  Vcl.Themes,
  Vcl.Styles,   { Registers the .vsf style class: without it TStyleManager cannot load a .vsf file }
  LightVcl.Visual.CheckBox;

type
  TLightCheckBoxAccess = class(TLightCheckBox);   { Opens the protected Loaded }

  TCustomFormAccess = class(TCustomForm);   { Opens the protected PopupChildren }

  { A form that is not a popup child of the main form.
    With MainFormOnTaskbar = TRUE (set by TAppData.Create) TCustomForm.CreateParams puts every new form into Application.MainForm.PopupChildren (Vcl.Forms.pas:7653-7657).
    The first SetStyle of the run makes the hidden main form of the test EXE recreate its window, and TCustomForm.DestroyHandle destroys
    the windows of its popup children with it (Vcl.Forms.pas:8088-8098). SetStyle then skips the test form, which has no handle any more (Vcl.Themes.pas:6135),
    so the style message never reaches the control under test (measured, T146). }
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
  { A skin whose check box glyph is 3 px wider than the one of the Windows style at 96 DPI (measured, T146) }
  TestSkinRelPath = 'Demo\VCL\Template App 3 Full\System\Skins\Light AmethystKamri.vsf';


{ Walks up from the EXE until it finds the test skin, so the test works whatever output folder the compiler used.
  Also tries LightSaber\<path>, for a test EXE of another project under C:\Projects\. }
function findTestSkin: string;
var
  Folder: string;
  i: Integer;
begin
  Folder:= ExtractFilePath(ParamStr(0));
  for i:= 0 to 6 do
  begin
    if FileExists(Folder + TestSkinRelPath)
    then EXIT(Folder + TestSkinRelPath);
    if FileExists(Folder + 'LightSaber\' + TestSkinRelPath)
    then EXIT(Folder + 'LightSaber\' + TestSkinRelPath);
    Folder:= ExtractFilePath(ExcludeTrailingPathDelimiter(Folder));
    if Folder = '' then BREAK;
  end;
  Result:= '';
end;


{ Makes the test skin the active VCL style.
  A style that is already registered cannot be loaded a second time (LoadFromFile raises), so TrySetStyle comes first. }
procedure activateTestSkin;
var
  FileName: string;
  Info: TStyleInfo;
begin
  FileName:= findTestSkin;
  Assert.IsTrue(FileName <> '', 'Test asset not found: ' + TestSkinRelPath);
  Assert.IsTrue(TStyleManager.IsValidStyle(FileName, Info), 'The test skin is not a valid .vsf: ' + FileName);

  if NOT TStyleManager.TrySetStyle(Info.Name, FALSE) then
  begin
    TStyleManager.LoadFromFile(FileName);
    TStyleManager.SetStyle(Info.Name);
  end;
  Assert.AreEqual(Info.Name, TStyleManager.ActiveStyle.Name, 'Precondition: the test skin must be the active style');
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


{ The width AutoSize must give, built from three parts measured here and not by the control:
  the caption's text width, measured on a canvas of our own with the control's font;
  the checkbox glyph as the active theme reports it (the theme part tbCheckBoxUncheckedNormal, which
  c:\Delphi\Delphi 13\source\vcl\Vcl.CheckLst.pas:487 draws), or 13 pixels at 96 DPI with no theme;
  the 4-pixel gap at 96 DPI between glyph and text (GLYPH_GAP in LightVcl.Visual.CheckBox.pas). }
function ExpectedAutoWidth(CheckBox: TLightCheckBox): Integer;
var
  BMP: TBitmap;
  DPI, GlyphWidth: Integer;
  GlyphSize: TSize;
begin
  BMP:= TBitmap.Create;
  try
    BMP.Canvas.Font:= CheckBox.Font;
    DPI:= GetDeviceCaps(BMP.Canvas.Handle, LOGPIXELSX);
    if StyleServices.Enabled
    AND StyleServices.GetElementSize(BMP.Canvas.Handle, StyleServices.GetElementDetails(tbCheckBoxUncheckedNormal), esActual, GlyphSize, DPI)
    AND (GlyphSize.Width > 0)
    then GlyphWidth:= GlyphSize.Width
    else GlyphWidth:= MulDiv(13, DPI, 96);
    Result:= BMP.Canvas.TextWidth(CheckBox.Caption) + GlyphWidth + MulDiv(4, DPI, 96);
  finally
    FreeAndNil(BMP);
  end;
end;


procedure TTesTLightCheckBox.Setup;
begin
  FTestForm:= NIL;
  FCheckBox:= NIL;
  FPageControl:= NIL;
  FTabSheet1:= NIL;
  FTabSheet2:= NIL;
  FStyleBefore:= TStyleManager.ActiveStyle.Name;
end;


procedure TTesTLightCheckBox.TearDown;
begin
  CleanupControls;
  setStyleAndRunQueue(FStyleBefore);
end;


function TTesTLightCheckBox.newAutoSizeBox(const aCaption: string): TCheckBox;
var
  CubicCheckBox: TLightCheckBox;
begin
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Caption:= aCaption;
  CubicCheckBox.AutoSize:= TRUE;
  Result:= CubicCheckBox;
end;


procedure TTesTLightCheckBox.CleanupControls;
begin
  { Child controls are freed by their parent }
  FreeAndNil(FTestForm);
  FCheckBox:= NIL;
  FPageControl:= NIL;
  FTabSheet1:= NIL;
  FTabSheet2:= NIL;
end;


{ Constructor Tests }

procedure TTesTLightCheckBox.TestCreate_AutoSizeDefaultFalse;
var
  CubicCheckBox: TLightCheckBox;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;

  Assert.IsFalse(CubicCheckBox.AutoSize, 'AutoSize should default to FALSE');
  FCheckBox:= CubicCheckBox;
end;


procedure TTesTLightCheckBox.TestCreate_ValidOwner;
var
  CubicCheckBox: TLightCheckBox;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;

  Assert.IsNotNull(CubicCheckBox, 'CheckBox should be created');
  { AreEqual is generic and cannot reconcile a TForm with a TComponent (E2532). AreSame takes
    two TObject and is the right question anyway: is the owner THIS form? }
  Assert.AreSame(TObject(FTestForm), TObject(CubicCheckBox.Owner), 'Owner should be set correctly');
  FCheckBox:= CubicCheckBox;
end;


{ AutoSize Property Tests }

procedure TTesTLightCheckBox.TestAutoSize_SetTrue_AdjustsWidth;
var
  CubicCheckBox: TLightCheckBox;
  OriginalWidth: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Caption:= 'Test Caption';
  OriginalWidth:= CubicCheckBox.Width;

  CubicCheckBox.AutoSize:= TRUE;

  { Width should be adjusted to fit caption }
  Assert.AreNotEqual(OriginalWidth, CubicCheckBox.Width, 'Width should change when AutoSize is enabled');
  Assert.AreEqual(ExpectedAutoWidth(CubicCheckBox), CubicCheckBox.Width, 'Width must be the caption text + the glyph + the gap');
  FCheckBox:= CubicCheckBox;
end;


procedure TTesTLightCheckBox.TestAutoSize_SetFalse_NoAdjustment;
var
  CubicCheckBox: TLightCheckBox;
  OriginalWidth: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Width:= 200;
  OriginalWidth:= CubicCheckBox.Width;
  CubicCheckBox.Caption:= 'Short';

  { AutoSize is already FALSE by default, setting it explicitly should not change width }
  CubicCheckBox.AutoSize:= FALSE;

  Assert.AreEqual(OriginalWidth, CubicCheckBox.Width, 'Width should not change when AutoSize is FALSE');
  FCheckBox:= CubicCheckBox;
end;


procedure TTesTLightCheckBox.TestAutoSize_SetSameValue_NoChange;
var
  CubicCheckBox: TLightCheckBox;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Caption:= 'Test';
  CubicCheckBox.AutoSize:= TRUE;

  { A width set by hand survives until the next caption, font or style change, or the next creation of the control's window. Setting the same AutoSize value again must not run AdjustBounds. }
  CubicCheckBox.Width:= 500;
  CubicCheckBox.AutoSize:= TRUE;

  Assert.AreEqual(500, CubicCheckBox.Width, 'Setting the same AutoSize value must not re-run AdjustBounds');
  FCheckBox:= CubicCheckBox;
end;


{ Width Calculation Tests }

procedure TTesTLightCheckBox.TestWidth_ShortCaption;
var
  CubicCheckBox: TLightCheckBox;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  { A wide start, so only AdjustBounds can bring the width under 100 (the VCL default of 97 already is) }
  CubicCheckBox.Width:= 300;
  CubicCheckBox.Caption:= 'OK';
  Assert.AreEqual(300, CubicCheckBox.Width, 'Precondition: with AutoSize FALSE a caption change must not resize');
  CubicCheckBox.AutoSize:= TRUE;

  Assert.IsTrue(CubicCheckBox.Width < 100, 'Width should be small for short caption');
  Assert.IsTrue(CubicCheckBox.Width >= 21, 'Width should include checkbox indicator width');
  Assert.AreEqual(ExpectedAutoWidth(CubicCheckBox), CubicCheckBox.Width, 'Width must be the caption text + the glyph + the gap');
  FCheckBox:= CubicCheckBox;
end;


procedure TTesTLightCheckBox.TestWidth_LongCaption;
var
  CubicCheckBox: TLightCheckBox;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Caption:= 'This is a very long caption that should make the checkbox quite wide';
  CubicCheckBox.AutoSize:= TRUE;

  { Width should be large for long caption }
  Assert.IsTrue(CubicCheckBox.Width > 200, 'Width should be large for long caption');
  FCheckBox:= CubicCheckBox;
end;


procedure TTesTLightCheckBox.TestWidth_EmptyCaption;
var
  CubicCheckBox: TLightCheckBox;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Caption:= '';
  CubicCheckBox.AutoSize:= TRUE;

  { An empty caption gives Width = TextWidth('') + glyph + gap = 0 + glyph + 4
    (LightVcl.Visual.CheckBox.pas, AdjustBounds). The old lower bound of 21 was a guess and is
    above what the themed glyph actually measures here. The real floor is FALLBACK_GLYPH_WIDTH,
    which that unit documents as 13 at 96 dots per inch. }
  Assert.IsTrue(CubicCheckBox.Width >= 13, 'Width should include the checkbox glyph');
  Assert.IsTrue(CubicCheckBox.Width < 50, 'Width should be minimal for empty caption');
  FCheckBox:= CubicCheckBox;
end;


procedure TTesTLightCheckBox.TestWidth_CaptionChange_WidthAdjusts;
var
  CubicCheckBox: TLightCheckBox;
  ShortCaptionWidth: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Caption:= 'Short';
  CubicCheckBox.AutoSize:= TRUE;
  ShortCaptionWidth:= CubicCheckBox.Width;

  { Change caption to longer text }
  CubicCheckBox.Caption:= 'This is a much longer caption';

  Assert.IsTrue(CubicCheckBox.Width > ShortCaptionWidth, 'Width should increase when caption becomes longer');
  FCheckBox:= CubicCheckBox;
end;


{ Font Change Tests }

procedure TTesTLightCheckBox.TestFontChange_WithAutoSize_AdjustsWidth;
var
  CubicCheckBox: TLightCheckBox;
  WidthWithSmallFont: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Caption:= 'Test Caption';
  CubicCheckBox.Font.Size:= 8;
  CubicCheckBox.AutoSize:= TRUE;
  WidthWithSmallFont:= CubicCheckBox.Width;

  { Change to larger font }
  CubicCheckBox.Font.Size:= 24;

  Assert.IsTrue(CubicCheckBox.Width > WidthWithSmallFont, 'Width should increase with larger font');
  FCheckBox:= CubicCheckBox;
end;


procedure TTesTLightCheckBox.TestFontChange_WithoutAutoSize_NoWidthChange;
var
  CubicCheckBox: TLightCheckBox;
  OriginalWidth: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Caption:= 'Test Caption';
  CubicCheckBox.Width:= 150;
  OriginalWidth:= CubicCheckBox.Width;
  { AutoSize is FALSE by default }

  { Change font size }
  CubicCheckBox.Font.Size:= 24;

  Assert.AreEqual(OriginalWidth, CubicCheckBox.Width, 'Width should not change when AutoSize is FALSE');
  FCheckBox:= CubicCheckBox;
end;


{ The height of one text line in the font of the control, measured on a canvas of our own }
function LineHeight(Font: TFont): Integer;
var BMP: TBitmap;
begin
  BMP:= TBitmap.Create;
  try
    BMP.Canvas.Font:= Font;
    Result:= BMP.Canvas.TextHeight('gp');
  finally
    FreeAndNil(BMP);
  end;
end;


procedure TTesTLightCheckBox.TestFontChange_WithAutoSize_HeightFitsText;
var OldHeight: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Font.Name:= 'Segoe UI';
  FTestForm.Font.Size:= 9;
  FCheckBox:= newAutoSizeBox('Wrap long paragraphs');
  OldHeight:= FCheckBox.Height;

  FTestForm.Font.Size:= 12;    { The control takes the font of the form }
  Assert.IsTrue(LineHeight(FCheckBox.Font) > OldHeight, 'Precondition: the new font does not fit the old height');
  Assert.IsTrue(FCheckBox.Height >= LineHeight(FCheckBox.Font),
     'The height is ' + IntToStr(FCheckBox.Height) + ' px, the text needs ' + IntToStr(LineHeight(FCheckBox.Font)) + ' px');
end;


procedure TTesTLightCheckBox.TestFontChange_WithoutAutoSize_NoHeightChange;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FCheckBox:= TLightCheckBox.Create(FTestForm);
  FCheckBox.Parent:= FTestForm;
  FCheckBox.Height:= 17;
  FCheckBox.Font.Size:= 24;
  Assert.AreEqual(17, FCheckBox.Height, 'Height should not change when AutoSize is FALSE');
end;


{ A height that the designer chose bigger than the text is part of the layout }
procedure TTesTLightCheckBox.TestHeight_TallerThanText_Stays;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FCheckBox:= newAutoSizeBox('Wrap long paragraphs');
  FCheckBox.Height:= 60;
  FCheckBox.Caption:= 'Another page';
  Assert.AreEqual(60, FCheckBox.Height);
end;


{ A trip to a 200 % monitor and back must not leave the control taller }
procedure TTesTLightCheckBox.TestHeight_ScaleAndBack_Stays;
var OldHeight: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Font.Name:= 'Segoe UI';
  FTestForm.Font.Size:= 9;
  FCheckBox:= newAutoSizeBox('Wrap long paragraphs');
  OldHeight:= FCheckBox.Height;
  FTestForm.ScaleForPPI(192);
  Assert.IsTrue(FCheckBox.Height >= LineHeight(FCheckBox.Font), 'At 192 PPI the text must fit');
  FTestForm.ScaleForPPI(96);
  Assert.AreEqual(OldHeight, FCheckBox.Height);
end;


{ PageControl Inactive Tab Tests }

procedure TTesTLightCheckBox.TestPageControl_InactiveTab_StillWorks;
var
  CubicCheckBox, RefCheckBox: TLightCheckBox;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 500;
  FTestForm.Height:= 400;

  FPageControl:= TPageControl.Create(FTestForm);
  FPageControl.Parent:= FTestForm;
  FPageControl.Align:= alClient;

  FTabSheet1:= TTabSheet.Create(FPageControl);
  FTabSheet1.PageControl:= FPageControl;
  FTabSheet1.Caption:= 'Tab 1';

  FTabSheet2:= TTabSheet.Create(FPageControl);
  FTabSheet2.PageControl:= FPageControl;
  FTabSheet2.Caption:= 'Tab 2';

  { Place checkbox on the second (inactive) tab }
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTabSheet2;
  CubicCheckBox.Caption:= 'Checkbox on inactive tab';
  CubicCheckBox.Width:= 10;

  { The same caption on the form itself, as a reference }
  RefCheckBox:= TLightCheckBox.Create(FTestForm);
  RefCheckBox.Parent:= FTestForm;
  RefCheckBox.Caption:= CubicCheckBox.Caption;
  RefCheckBox.AutoSize:= TRUE;

  { Ensure first tab is active }
  FPageControl.ActivePage:= FTabSheet1;

  { Enable AutoSize - should work even on inactive tab }
  CubicCheckBox.AutoSize:= TRUE;

  Assert.AreNotEqual(10, CubicCheckBox.Width, 'AutoSize must resize the checkbox on the inactive tab');
  Assert.AreEqual(RefCheckBox.Width, CubicCheckBox.Width, 'The inactive tab must give the same width as the form');
  FCheckBox:= CubicCheckBox;
end;


{ Loaded Tests }

procedure TTesTLightCheckBox.TestLoaded_TriggersAdjustBounds;
var
  CubicCheckBox: TLightCheckBox;
  AutoWidth: Integer;
begin
  { Loaded (protected) is called through a cracker class: after streaming it must resize the control again. }
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Caption:= 'Test loaded behavior';
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.AutoSize:= TRUE;
  AutoWidth:= CubicCheckBox.Width;

  CubicCheckBox.Width:= 10;
  TLightCheckBoxAccess(CubicCheckBox).Loaded;

  Assert.AreEqual(AutoWidth, CubicCheckBox.Width, 'Loaded must run AdjustBounds');
  FCheckBox:= CubicCheckBox;
end;


{ HiDPI Tests }

{ T102. The form is scaled with ScaleForPPI, as VCL does when it moves to a monitor with another scale. Never shown.
  The reference for the check box is NOT the routine the control uses (StyleServices.GetElementSize):
  it is the Windows metric of a check mark at that DPI, SM_CXMENUCHECK, asked through GetSystemMetricsForDpi.
  The text width is measured on a canvas of our own with the scaled font (Font.Height is in pixels, so the DC's own DPI does not matter). }
procedure TTesTLightCheckBox.TestHiDpi_AutoWidthFitsGlyphAndText(PPI: Integer);
var
  CubicCheckBox: TLightCheckBox;
  BMP: TBitmap;
  TextW, GlyphW, Need: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CubicCheckBox:= TLightCheckBox.Create(FTestForm);
  CubicCheckBox.Parent:= FTestForm;
  CubicCheckBox.Caption:= 'Show this article on the front page';
  CubicCheckBox.AutoSize:= TRUE;

  FTestForm.ScaleForPPI(PPI);
  Assert.AreEqual(PPI, CubicCheckBox.Font.PixelsPerInch, 'Precondition: ScaleForPPI must scale the font of the check box');

  BMP:= TBitmap.Create;
  try
    BMP.Canvas.Font:= CubicCheckBox.Font;
    TextW:= BMP.Canvas.TextWidth(CubicCheckBox.Caption);
  finally
    FreeAndNil(BMP);
  end;
  GlyphW:= GetSystemMetricsForDpi(SM_CXMENUCHECK, PPI);
  Need:= TextW + GlyphW;

  Assert.IsTrue(CubicCheckBox.Width >= Need,
     Format('At %d PPI the width is %d px, but text %d + check box %d = %d px', [PPI, CubicCheckBox.Width, TextW, GlyphW, Need]));
  FCheckBox:= CubicCheckBox;
end;


{ Live skin change }

{ T146. The form is hidden, so TStyleManager.SetStyle SENDS it the style message (Vcl.Themes.pas:6139) and the
  resize happens before SetStyle returns. A visible form would get it by PostMessage, in a message loop that a console runner does not run.
  The reference is a control created under the new style, so it measures the glyph of that style from the start. }
procedure TTesTLightCheckBox.TestLiveSkinChange_AutoWidthFollowsSkin;
CONST
  Caption = 'Roger Waters';
var
  Live, Ref: TCheckBox;
  SystemWidth: Integer;
begin
  activateSystemStyle;
  FTestForm:= TUnownedForm.CreateNew(NIL);
  FTestForm.HandleNeeded;
  Live:= newAutoSizeBox(Caption);
  SystemWidth:= Live.Width;

  activateTestSkin;
  Ref:= newAutoSizeBox(Caption);
  Assert.AreNotEqual(SystemWidth, Ref.Width, 'Precondition: under the test skin the auto width must differ from the Windows style, or this test proves nothing');
  Assert.AreEqual(Ref.Width, Live.Width, 'After a live skin change the auto width must follow the glyph of the new skin');

  { And back to the Windows style. The style message made the hidden form recreate its window (Vcl.Forms.pas:6571), and a hidden form gets no new one by itself }
  FTestForm.HandleNeeded;
  activateSystemStyle;
  Assert.AreEqual(SystemWidth, Live.Width, 'After the switch back to the Windows style the auto width must be the Windows one again');
  FCheckBox:= Live;
end;


{ T146. SetStyle skips a form that has no window handle (Vcl.Themes.pas:6135), so the control gets no style message.
  Its window is created later, under the new style: the width must be measured again then. }
procedure TTesTLightCheckBox.TestLiveSkinChange_FormWithoutHandle;
CONST
  Caption = 'Roger Waters';
var
  Live, Ref: TCheckBox;
  SystemWidth: Integer;
begin
  activateSystemStyle;
  FTestForm:= TUnownedForm.CreateNew(NIL);
  Live:= newAutoSizeBox(Caption);
  SystemWidth:= Live.Width;
  Assert.IsFalse(FTestForm.HandleAllocated, 'Precondition: the form must have no window handle');

  activateTestSkin;
  Assert.IsFalse(FTestForm.HandleAllocated, 'Precondition: SetStyle must not create the window of the form');
  Live.HandleNeeded;   { Creates the window of the form too }

  Ref:= newAutoSizeBox(Caption);
  Assert.AreNotEqual(SystemWidth, Ref.Width, 'Precondition: under the test skin the auto width must differ from the Windows style, or this test proves nothing');
  Assert.AreEqual(Ref.Width, Live.Width, 'A control whose window is created after a skin change must measure the glyph of the new skin');
  FCheckBox:= Live;
end;


{ T150. VCL uses the StyleName of a control only while the global style is a skin (StyleServices in Vcl.Themes.pas), so the test runs under a skin.
  The own style is the Windows one, whose glyph is narrower: no skin with a wider glyph is in this repository. }
procedure TTesTLightCheckBox.TestOwnStyleName_AutoWidthFollowsOwnStyle;
CONST
  Caption = 'Roger Waters';
var
  Box: TCheckBox;
  SkinWidth, SystemWidth: Integer;
begin
  activateSystemStyle;
  FTestForm:= TUnownedForm.CreateNew(NIL);
  FTestForm.HandleNeeded;
  Box:= newAutoSizeBox(Caption);
  SystemWidth:= Box.Width;

  activateTestSkin;
  SkinWidth:= Box.Width;
  Assert.IsTrue(SystemWidth < SkinWidth, 'Precondition: the glyph of the skin must be wider than the one of Windows, or this test proves nothing');

  { TWinControl.DoStyleElementsChanged does nothing for a control without a window, and the skin change took the window away }
  Box.HandleNeeded;
  Box.StyleName:= TStyleManager.SystemStyleName;
  Assert.AreEqual(TStyleManager.SystemStyleName, StyleServices(Box).Name, 'Precondition: the control is painted with its own style');
  Assert.AreEqual(SystemWidth, Box.Width, 'The auto width must follow the glyph of the own style');

  Box.StyleName:= '';
  Assert.AreEqual(SkinWidth, Box.Width, 'Without its own style the control has the width of the global style again');
  FCheckBox:= Box;
end;


initialization
  TDUnitX.RegisterTestFixture(TTesTLightCheckBox);

end.
