unit Test.LightVcl.Visual.FreeDiskSpace;

{=============================================================================================================
   Unit tests for LightVcl.Visual.FreeDiskSpace.pas
   TFreeDiskSpace: a scroll box with one label and one progress bar per drive.

   The tests need at least one drive with a disk in it; drive C: always has one.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  Winapi.Windows,
  System.SysUtils,
  System.Classes,
  Vcl.Controls,
  Vcl.ComCtrls,
  Vcl.Forms,
  LightVcl.Visual.FreeDiskSpace;

type
  [TestFixture]
  TTestFreeDiskSpace = class
  private
    function firstProgressBar(Box: TFreeDiskSpace): TProgressBar;
  public
    [Test]
    procedure TestCreate_ProgressBarLayoutAt96;

    [Test]
    procedure TestHiDpi_ProgressBarScalesAt144;
  end;


implementation


function TTestFreeDiskSpace.firstProgressBar(Box: TFreeDiskSpace): TProgressBar;
begin
  for VAR i:= 0 to Box.ControlCount - 1 do
    if Box.Controls[i] is TProgressBar
    then EXIT(TProgressBar(Box.Controls[i]));
  Result:= NIL;
end;


{ The design values of the first progress bar on a 96 PPI form: Left 20, Height 14, Width 270 }
procedure TTestFreeDiskSpace.TestCreate_ProgressBarLayoutAt96;
VAR
  Form: TForm;
  Box: TFreeDiskSpace;
  Bar: TProgressBar;
begin
  Form:= TForm.CreateNew(NIL);
  try
    Box:= TFreeDiskSpace.Create(Form);
    Box.Parent:= Form;
    Box.HandleNeeded;
    Assert.IsTrue(Box.DriveCount > 0, 'Precondition: at least one drive (C:) was found');

    Bar:= firstProgressBar(Box);
    Assert.IsNotNull(Bar, 'Precondition: the first drive has a progress bar');
    Assert.AreEqual('Left=20 Height=14 Width=270',
                    'Left=' + IntToStr(Bar.Left) + ' Height=' + IntToStr(Bar.Height) + ' Width=' + IntToStr(Bar.Width));
  finally
    FreeAndNil(Form);
  end;
end;


{ A form that opens at 150 % (144 PPI). VCL scales the form and every child it holds before any window exists
  (here: ScaleForPPI on a form without a window, then TControl.SetParent scales the box and its children to the form's PPI).
  A size written in CreateWnd would land after that scaling and stay at its 96 PPI value. }
procedure TTestFreeDiskSpace.TestHiDpi_ProgressBarScalesAt144;
CONST
  PPI = 144;
VAR
  Form: TForm;
  Box: TFreeDiskSpace;
  Bar: TProgressBar;
begin
  Form:= TForm.CreateNew(NIL);
  try
    Form.ScaleForPPI(PPI);
    Box:= TFreeDiskSpace.Create(Form);
    Box.Parent:= Form;
    Assert.AreEqual(PPI, Box.CurrentPPI, 'Precondition: the box was scaled to 144 PPI before the window exists');

    Box.HandleNeeded;
    Bar:= firstProgressBar(Box);
    Assert.IsNotNull(Bar, 'Precondition: the first drive has a progress bar');

    { Left 20 -> 30, Height 14 -> 21, Width 270 -> 405 (TControl.ChangeScale scales the right edge: MulDiv(20 + 270) - MulDiv(20)). One string, so a failure shows all numbers }
    Assert.AreEqual(
      'Left=' + IntToStr(MulDiv(20, PPI, 96)) + ' Height=' + IntToStr(MulDiv(14, PPI, 96)) + ' Width=' + IntToStr(MulDiv(20 + 270, PPI, 96) - MulDiv(20, PPI, 96)),
      'Left=' + IntToStr(Bar.Left)            + ' Height=' + IntToStr(Bar.Height)          + ' Width=' + IntToStr(Bar.Width),
      'Progress bar at 144 PPI');
  finally
    FreeAndNil(Form);
  end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestFreeDiskSpace);

end.
