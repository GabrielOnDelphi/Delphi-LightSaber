unit Test.LightVcl.Visual.RadioButton;

{=============================================================================================================
   2026.12.12
   Unit tests for LightVcl.Visual.RadioButton.pas
   Tests the TLightRadioButton component - an auto-resizing radio button.
   No form is shown.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  Winapi.Windows,
  Vcl.Forms;

type
  [TestFixture]
  TTestLightRadioButton = class
  private
    FTestForm: TForm;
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
  end;

implementation

uses
  Vcl.Graphics,
  LightVcl.Visual.RadioButton;


procedure TTestLightRadioButton.Setup;
begin
  FTestForm:= NIL;
end;


procedure TTestLightRadioButton.TearDown;
begin
  FreeAndNil(FTestForm);   { Frees the radio button too }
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


initialization
  TDUnitX.RegisterTestFixture(TTestLightRadioButton);

end.
