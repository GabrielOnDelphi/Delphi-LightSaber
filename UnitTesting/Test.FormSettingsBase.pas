unit Test.FormSettingsBase;

{=============================================================================================================
   2026.12.23
   Unit tests for FormSettingsBase.pas
   T172: with the font of the main form, the button "Generate crash" cut its text and the label "Hide hint after" ran into its spin edit.
   No form is shown.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  FormSettingsBase;

type
  [TestFixture]
  TTestFormSettingsBase = class
  private
    FForm: TfrmSettingsBase;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;

    [Test]
    [TestCase('Font of the DFM', '10')]
    [TestCase('Bigger font',     '11')]
    procedure TestLayout_LabelEndsBeforeSpinEdit(FontSize: Integer);

    [Test]
    [TestCase('Font of the DFM', '10')]
    [TestCase('Bigger font',     '11')]
    procedure TestLayout_CrashButtonFitsItsText(FontSize: Integer);
  end;

implementation

uses
  Vcl.Graphics,
  LightCore.AppData;


procedure TTestFormSettingsBase.Setup;
begin
  FForm:= TfrmSettingsBase.Create(NIL, asNone);
end;


procedure TTestFormSettingsBase.TearDown;
begin
  FreeAndNil(FForm);
end;


procedure TTestFormSettingsBase.TestLayout_LabelEndsBeforeSpinEdit(FontSize: Integer);
var LabelEnd: Integer;
begin
  FForm.Font.Size:= FontSize;
  LabelEnd:= FForm.lblHintHide.Left + FForm.lblHintHide.Width;
  Assert.IsTrue(LabelEnd < FForm.spnHideHint.Left,
    'The label ends at ' + IntToStr(LabelEnd) + ', the spin edit starts at ' + IntToStr(FForm.spnHideHint.Left));
  Assert.IsTrue(FForm.spnHideHint.Left + FForm.spnHideHint.Width < FForm.GroupHelp.ClientWidth, 'The spin edit must stay inside its group box');
end;


{ The text measured on a canvas of our own, plus 8 px on each side for the border and some air.
  Not BCM_GETIDEALSIZE: a console program has no manifest for the version 6 controls, so the button does not answer it. }
procedure TTestFormSettingsBase.TestLayout_CrashButtonFitsItsText(FontSize: Integer);
var
  BMP: TBitmap;
  Need: Integer;
begin
  FForm.Font.Size:= FontSize;
  BMP:= TBitmap.Create;
  try
    BMP.Canvas.Font:= FForm.btnCrash.Font;
    Need:= BMP.Canvas.TextWidth(FForm.btnCrash.Caption) + 16;
  finally
    FreeAndNil(BMP);
  end;
  Assert.IsTrue(FForm.btnCrash.Width >= Need, 'The button is ' + IntToStr(FForm.btnCrash.Width) + ' px wide, its text needs ' + IntToStr(Need));
  Assert.IsTrue(FForm.btnCrash.Left + FForm.btnCrash.Width <= FForm.tabSystem.ClientWidth, 'The button must stay inside its page');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFormSettingsBase);

end.
