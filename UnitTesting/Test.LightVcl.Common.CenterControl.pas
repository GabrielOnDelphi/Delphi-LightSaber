unit Test.LightVcl.Common.CenterControl;

{=============================================================================================================
   Unit tests for LightVcl.Common.CenterControl.pas
   Tests form and control positioning/centering functions.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Types,
  System.Math,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.StdCtrls,
  Vcl.ExtCtrls;

type
  { A form that refuses to shrink below MinW x MinH, as a real window does through its Constraints.
    VCL applies the Constraints of a windowed control only when it has a window handle
    (TWinControl.WMWindowPosChanging), so a form with no handle needs this override to keep its size. }
  TUnshrinkableForm = class(TForm)
  public
    MinW, MinH: Integer;
    procedure SetBounds(ALeft, ATop, AWidth, AHeight: Integer); override;
  end;

  [TestFixture]
  TTestCenterControl = class
  private
    FTestForm: TForm;
    FChildForm: TForm;
    FPanel: TPanel;
    FButton: TButton;
    procedure CleanupForms;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { CorrectFormPositionDesktop Tests }
    [Test]
    procedure TestCorrectFormPositionDesktop_FormInBounds;

    [Test]
    procedure TestCorrectFormPositionDesktop_FormOffLeft;

    [Test]
    procedure TestCorrectFormPositionDesktop_FormOffTop;

    [Test]
    procedure TestCorrectFormPositionDesktop_FormOffRight;

    [Test]
    procedure TestCorrectFormPositionDesktop_FormOffBottom;

    [Test]
    procedure TestCorrectFormPositionDesktop_NilRaisesException;

    [Test]
    procedure TestCorrectFormPositionDesktop_WiderThanDesktop_LeftAtDesktopLeft;

    [Test]
    procedure TestCorrectFormPositionDesktop_TallerThanDesktop_TopAtDesktopTop;

    { CenterForm Tests }
    [Test]
    procedure TestCenterForm_CentersOnPrimaryMonitor;

    [Test]
    procedure TestCenterForm_WithParent_CentersInParent;

    [Test]
    procedure TestCenterForm_SmallForm;

    [Test]
    procedure TestCenterForm_NilRaisesException;

    [Test]
    procedure TestCenterForm_WithParent_NilFormRaisesException;

    [Test]
    procedure TestCenterForm_WithParent_NilParentRaisesException;

    { CorrectCtrlPosition Tests }
    [Test]
    procedure TestCorrectCtrlPosition_ControlInBounds;

    [Test]
    procedure TestCorrectCtrlPosition_ControlOffLeft;

    [Test]
    procedure TestCorrectCtrlPosition_ControlOffTop;

    [Test]
    procedure TestCorrectCtrlPosition_ControlTooWide;

    [Test]
    procedure TestCorrectCtrlPosition_ControlTooTall;

    [Test]
    procedure TestCorrectCtrlPosition_WithParentControl;

    [Test]
    procedure TestCorrectCtrlPosition_ConstrainedWiderThanParent_LeftAtZero;

    [Test]
    procedure TestCorrectCtrlPosition_ConstrainedTallerThanParent_TopAtZero;

    [Test]
    procedure TestCorrectCtrlPosition_NilCtrlRaisesException;

    [Test]
    procedure TestCorrectCtrlPosition_WithParent_NilCtrlRaisesException;

    [Test]
    procedure TestCorrectCtrlPosition_WithParent_NilParentRaisesException;

    [Test]
    procedure TestCorrectCtrlPosition_NegativeParentWidth_Raises;

    [Test]
    procedure TestCorrectCtrlPosition_NegativeParentHeight_Raises;

    [Test]
    procedure TestCorrectCtrlPosition_ZeroParentSize_DoesNotRaise;

    { CenterInvalidChild Tests }
    [Test]
    procedure TestCenterInvalidChild_ValidPosition_NoChange;

    [Test]
    procedure TestCenterInvalidChild_OffLeft_Centers;

    [Test]
    procedure TestCenterInvalidChild_OffTop_Centers;

    [Test]
    procedure TestCenterInvalidChild_OffRight_Centers;

    [Test]
    procedure TestCenterInvalidChild_OffBottom_Centers;

    [Test]
    procedure TestCenterInvalidChild_NilCtrlRaisesException;

    [Test]
    procedure TestCenterInvalidChild_NilParentRaisesException;

    { CenterChild Tests }
    [Test]
    procedure TestCenterChild_CentersHorizontally;

    [Test]
    procedure TestCenterChild_CentersVertically;

    [Test]
    procedure TestCenterChild_ChildBiggerThanParent_SetsToZero;

    [Test]
    procedure TestCenterChild_NilCtrlRaisesException;

    [Test]
    procedure TestCenterChild_NilParentRaisesException;

    { CenterChildX Tests }
    [Test]
    procedure TestCenterChildX_CentersHorizontallyOnly;

    [Test]
    procedure TestCenterChildX_DoesNotChangeTop;

    [Test]
    procedure TestCenterChildX_ChildBiggerThanParent_SetsToZero;

    [Test]
    procedure TestCenterChildX_NilCtrlRaisesException;

    [Test]
    procedure TestCenterChildX_NilParentRaisesException;

    { CorrectMDIFormPosition Tests }
    [Test]
    procedure TestCorrectMDIFormPosition_NoException;

    [Test]
    procedure TestCorrectMDIFormPosition_NilRaisesException;
  end;

implementation

uses
  LightVcl.Common.CenterControl;


{ TUnshrinkableForm }

procedure TUnshrinkableForm.SetBounds(ALeft, ATop, AWidth, AHeight: Integer);
begin
  inherited SetBounds(ALeft, ATop, Max(AWidth, MinW), Max(AHeight, MinH));
end;


procedure TTestCenterControl.Setup;
begin
  FTestForm:= NIL;
  FChildForm:= NIL;
  FPanel:= NIL;
  FButton:= NIL;
end;


procedure TTestCenterControl.TearDown;
begin
  CleanupForms;
end;


procedure TTestCenterControl.CleanupForms;
begin
  FreeAndNil(FButton);
  FreeAndNil(FPanel);
  FreeAndNil(FChildForm);
  FreeAndNil(FTestForm);
end;


{ CorrectFormPositionDesktop Tests }

procedure TTestCenterControl.TestCorrectFormPositionDesktop_FormInBounds;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Left:= 100;
  FTestForm.Top:= 100;
  FTestForm.Width:= 400;
  FTestForm.Height:= 300;

  CorrectFormPositionDesktop(FTestForm);

  { Form should remain at same position since it's within bounds }
  Assert.AreEqual(100, FTestForm.Left, 'Left should remain 100');
  Assert.AreEqual(100, FTestForm.Top, 'Top should remain 100');
end;


procedure TTestCenterControl.TestCorrectFormPositionDesktop_FormOffLeft;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Left:= -500;
  FTestForm.Top:= 100;
  FTestForm.Width:= 400;
  FTestForm.Height:= 300;

  CorrectFormPositionDesktop(FTestForm);

  { Form should be moved back onto the virtual desktop. Note: the virtual desktop can start at a
    NEGATIVE coordinate (secondary monitor left of primary), so compare against Screen.DesktopLeft, not 0. }
  Assert.IsTrue(FTestForm.Left >= Screen.DesktopLeft, 'Left should be >= Screen.DesktopLeft after correction');
end;


procedure TTestCenterControl.TestCorrectFormPositionDesktop_FormOffTop;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Left:= 100;
  FTestForm.Top:= -500;
  FTestForm.Width:= 400;
  FTestForm.Height:= 300;

  CorrectFormPositionDesktop(FTestForm);

  { Form should be moved back onto the virtual desktop (origin can be negative on multi-monitor) }
  Assert.IsTrue(FTestForm.Top >= Screen.DesktopTop, 'Top should be >= Screen.DesktopTop after correction');
end;


procedure TTestCenterControl.TestCorrectFormPositionDesktop_FormOffRight;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 400;
  FTestForm.Height:= 300;
  FTestForm.Left:= Screen.DesktopWidth + 100;
  FTestForm.Top:= 100;

  CorrectFormPositionDesktop(FTestForm);

  { Form should be moved back into desktop (right edge of the virtual desktop is DesktopLeft+DesktopWidth) }
  Assert.IsTrue(FTestForm.Left + FTestForm.Width <= Screen.DesktopLeft + Screen.DesktopWidth,
    'Form right edge should be within desktop');
end;


procedure TTestCenterControl.TestCorrectFormPositionDesktop_FormOffBottom;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 400;
  FTestForm.Height:= 300;
  FTestForm.Left:= 100;
  FTestForm.Top:= Screen.DesktopHeight + 100;

  CorrectFormPositionDesktop(FTestForm);

  { Form should be moved back into desktop (bottom edge of the virtual desktop is DesktopTop+DesktopHeight) }
  Assert.IsTrue(FTestForm.Top + FTestForm.Height <= Screen.DesktopTop + Screen.DesktopHeight,
    'Form bottom edge should be within desktop');
end;


procedure TTestCenterControl.TestCorrectFormPositionDesktop_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      CorrectFormPositionDesktop(NIL);
    end,
    Exception);
end;


{ The shrink to the desktop width does not take, so the space left for Left is "desktop width minus a bigger form width" }
procedure TTestCenterControl.TestCorrectFormPositionDesktop_WiderThanDesktop_LeftAtDesktopLeft;
var
  Form: TUnshrinkableForm;
begin
  Form:= TUnshrinkableForm.CreateNew(NIL);
  FTestForm:= Form;   { TearDown frees it }
  Form.MinW:= Screen.DesktopWidth + 300;
  Form.Width:= Form.MinW;
  Form.Height:= 300;
  Form.Left:= Screen.DesktopLeft + 50;
  Form.Top:= Screen.DesktopTop + 50;

  CorrectFormPositionDesktop(Form);

  Assert.AreEqual(Screen.DesktopWidth + 300, Form.Width, 'Precondition: the form refused to shrink to the desktop width');
  Assert.AreEqual(Screen.DesktopLeft, Form.Left, 'A form wider than the desktop goes to the left edge of the desktop');
  Assert.AreEqual(Screen.DesktopTop + 50, Form.Top, 'Top was inside the desktop and must not change');
end;


procedure TTestCenterControl.TestCorrectFormPositionDesktop_TallerThanDesktop_TopAtDesktopTop;
var
  Form: TUnshrinkableForm;
begin
  Form:= TUnshrinkableForm.CreateNew(NIL);
  FTestForm:= Form;   { TearDown frees it }
  Form.MinH:= Screen.DesktopHeight + 300;
  Form.Width:= 400;
  Form.Height:= Form.MinH;
  Form.Left:= Screen.DesktopLeft + 50;
  Form.Top:= Screen.DesktopTop + 50;

  CorrectFormPositionDesktop(Form);

  Assert.AreEqual(Screen.DesktopHeight + 300, Form.Height, 'Precondition: the form refused to shrink to the desktop height');
  Assert.AreEqual(Screen.DesktopTop, Form.Top, 'A form taller than the desktop goes to the top edge of the desktop');
  Assert.AreEqual(Screen.DesktopLeft + 50, Form.Left, 'Left was inside the desktop and must not change');
end;


{ CenterForm Tests }

procedure TTestCenterControl.TestCenterForm_CentersOnPrimaryMonitor;
var
  WorkArea: TRect;
  ExpectedLeft, ExpectedTop: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 400;
  FTestForm.Height:= 300;

  CenterForm(FTestForm);

  WorkArea:= Screen.PrimaryMonitor.WorkareaRect;
  ExpectedLeft:= WorkArea.Left + ((WorkArea.Width - FTestForm.Width) div 2);
  ExpectedTop:= WorkArea.Top + ((WorkArea.Height - FTestForm.Height) div 2);

  Assert.AreEqual(ExpectedLeft, FTestForm.Left, 'Form should be centered horizontally');
  Assert.AreEqual(ExpectedTop, FTestForm.Top, 'Form should be centered vertically');
end;


procedure TTestCenterControl.TestCenterForm_WithParent_CentersInParent;
var
  ExpectedLeft, ExpectedTop: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Left:= 100;
  FTestForm.Top:= 100;
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FChildForm:= TForm.CreateNew(NIL);
  FChildForm.Width:= 400;
  FChildForm.Height:= 300;

  CenterForm(FChildForm, FTestForm);

  ExpectedLeft:= FTestForm.Left + ((FTestForm.ClientWidth - FChildForm.Width) div 2);
  ExpectedTop:= FTestForm.Top + ((FTestForm.ClientHeight - FChildForm.Height) div 2);

  Assert.AreEqual(ExpectedLeft, FChildForm.Left, 'Child should be centered horizontally in parent');
  Assert.AreEqual(ExpectedTop, FChildForm.Top, 'Child should be centered vertically in parent');
end;


procedure TTestCenterControl.TestCenterForm_SmallForm;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 100;
  FTestForm.Height:= 50;

  CenterForm(FTestForm);

  { Small form should still center correctly }
  Assert.IsTrue(FTestForm.Left > 0, 'Small form should have positive Left');
  Assert.IsTrue(FTestForm.Top > 0, 'Small form should have positive Top');
end;


procedure TTestCenterControl.TestCenterForm_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      CenterForm(NIL);
    end,
    Exception);
end;


procedure TTestCenterControl.TestCenterForm_WithParent_NilFormRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);

  Assert.WillRaise(
    procedure
    begin
      CenterForm(NIL, FTestForm);
    end,
    Exception);
end;


procedure TTestCenterControl.TestCenterForm_WithParent_NilParentRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);

  Assert.WillRaise(
    procedure
    begin
      CenterForm(FTestForm, NIL);
    end,
    Exception);
end;


{ CorrectCtrlPosition Tests }

procedure TTestCenterControl.TestCorrectCtrlPosition_ControlInBounds;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= 100;
  FButton.Top:= 100;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CorrectCtrlPosition(FButton, FTestForm.ClientWidth, FTestForm.ClientHeight);

  Assert.AreEqual(100, FButton.Left, 'Left should remain 100');
  Assert.AreEqual(100, FButton.Top, 'Top should remain 100');
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_ControlOffLeft;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= -100;
  FButton.Top:= 100;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CorrectCtrlPosition(FButton, FTestForm.ClientWidth, FTestForm.ClientHeight);

  Assert.AreEqual(0, FButton.Left, 'Left should be corrected to 0');
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_ControlOffTop;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= 100;
  FButton.Top:= -100;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CorrectCtrlPosition(FButton, FTestForm.ClientWidth, FTestForm.ClientHeight);

  Assert.AreEqual(0, FButton.Top, 'Top should be corrected to 0');
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_ControlTooWide;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 400;
  FTestForm.Height:= 300;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= 0;
  FButton.Top:= 0;
  FButton.Width:= 1000;
  FButton.Height:= 30;

  CorrectCtrlPosition(FButton, FTestForm.ClientWidth, FTestForm.ClientHeight);

  Assert.IsTrue(FButton.Width <= FTestForm.ClientWidth,
    'Width should be clamped to parent width');
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_ControlTooTall;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 400;
  FTestForm.Height:= 300;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= 0;
  FButton.Top:= 0;
  FButton.Width:= 100;
  FButton.Height:= 1000;

  CorrectCtrlPosition(FButton, FTestForm.ClientWidth, FTestForm.ClientHeight);

  Assert.IsTrue(FButton.Height <= FTestForm.ClientHeight,
    'Height should be clamped to parent height');
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_WithParentControl;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;
  FPanel.Width:= 400;
  FPanel.Height:= 300;

  FButton:= TButton.Create(FPanel);
  FButton.Parent:= FPanel;
  FButton.Left:= -50;
  FButton.Top:= -50;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CorrectCtrlPosition(FButton, FPanel);

  Assert.AreEqual(0, FButton.Left, 'Left should be corrected to 0');
  Assert.AreEqual(0, FButton.Top, 'Top should be corrected to 0');
end;


{ TShape is a TGraphicControl: TControl.SetBounds applies its Constraints with no window handle and no form.
  So Constraints.MinWidth stops the shrink to the parent width, as it does for a real window. }
procedure TTestCenterControl.TestCorrectCtrlPosition_ConstrainedWiderThanParent_LeftAtZero;
var
  Shape: TShape;
begin
  Shape:= TShape.Create(NIL);
  try
    Shape.Constraints.MinWidth:= 500;
    Shape.SetBounds(50, 10, 500, 30);

    CorrectCtrlPosition(Shape, 300, 300);

    Assert.AreEqual(500, Shape.Width, 'Precondition: Constraints.MinWidth kept the control wider than the parent');
    Assert.AreEqual(0, Shape.Left, 'A control wider than the parent goes to Left 0');
    Assert.AreEqual(10, Shape.Top, 'Top was inside the parent and must not change');
  finally
    FreeAndNil(Shape);
  end;
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_ConstrainedTallerThanParent_TopAtZero;
var
  Shape: TShape;
begin
  Shape:= TShape.Create(NIL);
  try
    Shape.Constraints.MinHeight:= 500;
    Shape.SetBounds(10, 50, 30, 500);

    CorrectCtrlPosition(Shape, 300, 300);

    Assert.AreEqual(500, Shape.Height, 'Precondition: Constraints.MinHeight kept the control taller than the parent');
    Assert.AreEqual(0, Shape.Top, 'A control taller than the parent goes to Top 0');
    Assert.AreEqual(10, Shape.Left, 'Left was inside the parent and must not change');
  finally
    FreeAndNil(Shape);
  end;
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_NilCtrlRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      CorrectCtrlPosition(NIL, 800, 600);
    end,
    Exception);
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_WithParent_NilCtrlRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);

  Assert.WillRaise(
    procedure
    begin
      CorrectCtrlPosition(NIL, FTestForm);
    end,
    Exception);
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_WithParent_NilParentRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;

  Assert.WillRaise(
    procedure
    begin
      CorrectCtrlPosition(FButton, NIL);
    end,
    Exception);
end;


{ A negative parent size is a caller bug (every caller passes a client size, which is never negative).
  -1 is one past the edge 0. The control must keep its bounds: the routine raises before it changes anything. }
procedure TTestCenterControl.TestCorrectCtrlPosition_NegativeParentWidth_Raises;
var
  Shape: TShape;
begin
  Shape:= TShape.Create(NIL);
  try
    Shape.SetBounds(10, 20, 30, 40);
    Assert.WillRaise(
      procedure
      begin
        CorrectCtrlPosition(Shape, -1, 300);
      end,
      EArgumentOutOfRangeException);
    Assert.AreEqual(30, Shape.Width, 'The control must keep its width');
    Assert.AreEqual(10, Shape.Left,  'The control must keep its Left');
  finally
    FreeAndNil(Shape);
  end;
end;


procedure TTestCenterControl.TestCorrectCtrlPosition_NegativeParentHeight_Raises;
var
  Shape: TShape;
begin
  Shape:= TShape.Create(NIL);
  try
    Shape.SetBounds(10, 20, 30, 40);
    Assert.WillRaise(
      procedure
      begin
        CorrectCtrlPosition(Shape, 300, -1);
      end,
      EArgumentOutOfRangeException);
    Assert.AreEqual(40, Shape.Height, 'The control must keep its height');
    Assert.AreEqual(20, Shape.Top,    'The control must keep its Top');
  finally
    FreeAndNil(Shape);
  end;
end;


{ 0 is the edge itself: a parent with no client area is legal, and the control shrinks to 0 x 0 at 0,0 }
procedure TTestCenterControl.TestCorrectCtrlPosition_ZeroParentSize_DoesNotRaise;
var
  Shape: TShape;
begin
  Shape:= TShape.Create(NIL);
  try
    Shape.SetBounds(10, 20, 30, 40);
    CorrectCtrlPosition(Shape, 0, 0);
    Assert.AreEqual(0, Shape.Width,  'Width');
    Assert.AreEqual(0, Shape.Height, 'Height');
    Assert.AreEqual(0, Shape.Left,   'Left');
    Assert.AreEqual(0, Shape.Top,    'Top');
  finally
    FreeAndNil(Shape);
  end;
end;


{ CenterInvalidChild Tests }

procedure TTestCenterControl.TestCenterInvalidChild_ValidPosition_NoChange;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= 100;
  FButton.Top:= 100;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CenterInvalidChild(FButton, FTestForm);

  { Position is valid, should not change }
  Assert.AreEqual(100, FButton.Left, 'Left should remain unchanged');
  Assert.AreEqual(100, FButton.Top, 'Top should remain unchanged');
end;


procedure TTestCenterControl.TestCenterInvalidChild_OffLeft_Centers;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= -100;
  FButton.Top:= 100;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CenterInvalidChild(FButton, FTestForm);

  { Should be centered }
  Assert.IsTrue(FButton.Left > 0, 'Left should be centered (positive)');
end;


procedure TTestCenterControl.TestCenterInvalidChild_OffTop_Centers;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= 100;
  FButton.Top:= -100;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CenterInvalidChild(FButton, FTestForm);

  { Should be centered }
  Assert.IsTrue(FButton.Top > 0, 'Top should be centered (positive)');
end;


procedure TTestCenterControl.TestCenterInvalidChild_OffRight_Centers;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= 1000;
  FButton.Top:= 100;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CenterInvalidChild(FButton, FTestForm);

  { Should be centered }
  Assert.IsTrue(FButton.Left < FTestForm.Width, 'Left should be within parent');
end;


procedure TTestCenterControl.TestCenterInvalidChild_OffBottom_Centers;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= 100;
  FButton.Top:= 1000;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CenterInvalidChild(FButton, FTestForm);

  { Should be centered }
  Assert.IsTrue(FButton.Top < FTestForm.ClientHeight, 'Top should be within parent');
end;


procedure TTestCenterControl.TestCenterInvalidChild_NilCtrlRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);

  Assert.WillRaise(
    procedure
    begin
      CenterInvalidChild(NIL, FTestForm);
    end,
    Exception);
end;


procedure TTestCenterControl.TestCenterInvalidChild_NilParentRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;

  Assert.WillRaise(
    procedure
    begin
      CenterInvalidChild(FButton, NIL);
    end,
    Exception);
end;


{ CenterChild Tests }

procedure TTestCenterControl.TestCenterChild_CentersHorizontally;
var
  ExpectedLeft: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CenterChild(FButton, FTestForm);

  ExpectedLeft:= (FTestForm.ClientWidth - FButton.Width) div 2;
  Assert.AreEqual(ExpectedLeft, FButton.Left, 'Button should be centered horizontally');
end;


procedure TTestCenterControl.TestCenterChild_CentersVertically;
var
  ExpectedTop: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CenterChild(FButton, FTestForm);

  ExpectedTop:= (FTestForm.ClientHeight - FButton.Height) div 2;
  Assert.AreEqual(ExpectedTop, FButton.Top, 'Button should be centered vertically');
end;


procedure TTestCenterControl.TestCenterChild_ChildBiggerThanParent_SetsToZero;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 200;
  FTestForm.Height:= 150;

  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;
  FPanel.Width:= 400;
  FPanel.Height:= 300;

  CenterChild(FPanel, FTestForm);

  { When child is bigger than parent, position should be 0 }
  Assert.AreEqual(0, FPanel.Left, 'Left should be 0 when child wider than parent');
  Assert.AreEqual(0, FPanel.Top, 'Top should be 0 when child taller than parent');
end;


procedure TTestCenterControl.TestCenterChild_NilCtrlRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);

  Assert.WillRaise(
    procedure
    begin
      CenterChild(NIL, FTestForm);
    end,
    Exception);
end;


procedure TTestCenterControl.TestCenterChild_NilParentRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;

  Assert.WillRaise(
    procedure
    begin
      CenterChild(FButton, NIL);
    end,
    Exception);
end;


{ CenterChildX Tests }

procedure TTestCenterControl.TestCenterChildX_CentersHorizontallyOnly;
var
  ExpectedLeft: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Width:= 100;
  FButton.Height:= 30;

  CenterChildX(FButton, FTestForm);

  ExpectedLeft:= (FTestForm.ClientWidth - FButton.Width) div 2;
  Assert.AreEqual(ExpectedLeft, FButton.Left, 'Button should be centered horizontally');
end;


procedure TTestCenterControl.TestCenterChildX_DoesNotChangeTop;
var
  OriginalTop: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Left:= 10;
  FButton.Top:= 50;
  FButton.Width:= 100;
  FButton.Height:= 30;

  OriginalTop:= FButton.Top;

  CenterChildX(FButton, FTestForm);

  Assert.AreEqual(OriginalTop, FButton.Top, 'Top should not change when centering X only');
end;


procedure TTestCenterControl.TestCenterChildX_ChildBiggerThanParent_SetsToZero;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 200;
  FTestForm.Height:= 150;

  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;
  FPanel.Width:= 400;
  FPanel.Height:= 100;

  CenterChildX(FPanel, FTestForm);

  { When child is wider than parent, Left should be 0 }
  Assert.AreEqual(0, FPanel.Left, 'Left should be 0 when child wider than parent');
end;


procedure TTestCenterControl.TestCenterChildX_NilCtrlRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);

  Assert.WillRaise(
    procedure
    begin
      CenterChildX(NIL, FTestForm);
    end,
    Exception);
end;


procedure TTestCenterControl.TestCenterChildX_NilParentRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;

  Assert.WillRaise(
    procedure
    begin
      CenterChildX(FButton, NIL);
    end,
    Exception);
end;


{ CorrectMDIFormPosition Tests }

procedure TTestCenterControl.TestCorrectMDIFormPosition_NoException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Width:= 800;
  FTestForm.Height:= 600;

  { CorrectMDIFormPosition should not raise exception even with no MDI children }
  Assert.WillNotRaise(
    procedure
    begin
      CorrectMDIFormPosition(FTestForm);
    end);
end;


procedure TTestCenterControl.TestCorrectMDIFormPosition_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      CorrectMDIFormPosition(NIL);
    end,
    Exception);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestCenterControl);

end.
