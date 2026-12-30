unit Test.LightVcl.Visual.ModalFrame;
{ KEEP: permanent regression tests, linked by UnitTesting\Tests_LightVcl.Visual.dpr }
{=============================================================================================================
   2026.12.29
   Unit tests for LightVcl.Visual.ModalFrame.pas
   Only the colours: the painting needs a modal window, so it is checked on screenshots.
   The limits 3 (a line) and 4.5 (small text) are those of WCAG 2: https://www.w3.org/TR/WCAG22/#contrast-minimum and #non-text-contrast
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  Vcl.Graphics,
  LightVcl.Visual.SvgSpeedButton,
  LightVcl.Visual.ModalFrame;

type
  [TestFixture]
  TTestModalFrame = class
  public
    [Test]
    [TestCase('Black',      '$000000')]
    [TestCase('Dark blue',  '$3E2418')]
    [TestCase('Dark grey',  '$2B2B2B')]
    [TestCase('Light grey', '$F0F0F0')]
    [TestCase('White',      '$FFFFFF')]
    procedure Line_StandsOutOnTheBody(Body: Integer);
    [Test]
    procedure Text_IsReadableOnTheTitle;
    [Test]
    procedure Inactive_OnlyTheTitleChanges;
  end;

implementation


procedure TTestModalFrame.Line_StandsOutOnTheBody(Body: Integer);
begin
  Assert.IsTrue(ContrastRatio(ModalFrameColors(Body, TRUE).Line, Body) >= 3);
end;


procedure TTestModalFrame.Text_IsReadableOnTheTitle;
var Active: Boolean;
begin
  for Active:= FALSE to TRUE do
    Assert.IsTrue(ContrastRatio(ModalFrameColors(clBlack, Active).Text, ModalFrameColors(clBlack, Active).Title) >= 4.5);
end;


procedure TTestModalFrame.Inactive_OnlyTheTitleChanges;
begin
  Assert.AreEqual(Integer(ModalFrameColors(clBlack, TRUE).Line), Integer(ModalFrameColors(clBlack, FALSE).Line));
  Assert.IsTrue(ContrastRatio(clWhite, ModalFrameColors(clBlack, FALSE).Title) > ContrastRatio(clWhite, ModalFrameColors(clBlack, TRUE).Title), 'darker without the focus');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestModalFrame);

end.
