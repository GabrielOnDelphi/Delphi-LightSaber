unit Test.LightVcl.Common.Window;

{=============================================================================================================
   Unit tests for LightVcl.Common.Window.pas
   Tests window finding, visibility, and manipulation functions.
   The tests of the routines in LightCore.Win.Window.pas are in Test.LightCore.Win.Window.pas.

   Note: Many functions interact with the Windows shell and other applications.
   Tests are designed to verify basic functionality without modifying system state.
   Functions that minimize/restore other applications are NOT tested to avoid disruption.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  Winapi.Windows,
  Vcl.Forms,
  LightVcl.Common.Window;

type
  [TestFixture]
  TTestWindow = class
  private
    FTestForm: TForm;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { FindWindowByTitle Tests }
    [Test]
    procedure Test_FindWindowByTitle_NonExistent_ReturnsZero;

    [Test]
    procedure Test_FindWindowByTitle_PartialMatch_FindsWindow;

    { FindChildForm Tests }
    [Test]
    procedure Test_FindChildForm_NilParent_RaisesException;

    [Test]
    procedure Test_FindChildForm_EmptyClassName_RaisesException;

    [Test]
    procedure Test_FindChildForm_NonMDI_ReturnsZero;

    { KeepOnTop Tests }
    [Test]
    procedure Test_KeepOnTop_NilForm_RaisesException;

    [Test]
    procedure Test_KeepOnTop_ValidForm_SetsAndClearsTopmost;

    { MaximizeForm Tests }
    [Test]
    procedure Test_MaximizeForm_NilForm_RaisesException;

    [Test]
    procedure Test_MaximizeForm_OneForm_RestoresBounds;

    [Test]
    procedure Test_MaximizeForm_TwoForms_EachRestoresOwnBounds;

    [Test]
    procedure Test_MaximizeForm_FreedForm_BoundsNotShared;

    [Test]
    procedure Test_MaximizeForm_MaximizedTwice_RestoresTheFirstBounds;

    [Test]
    procedure Test_MaximizeForm_RestoredTwice_KeepsTheNewPlace;

    [Test]
    procedure Test_MaximizeForm_RestoresBorderAndStyle;

    [Test]
    procedure Test_MaximizeForm_RestoreWithoutMaximize_ChangesNothing;
  end;


implementation


procedure TTestWindow.Setup;
begin
  FTestForm:= TForm.CreateNew(nil);
  FTestForm.Width:= 300;
  FTestForm.Height:= 200;
  FTestForm.Caption:= 'LightSaber Test Window';
end;


procedure TTestWindow.TearDown;
begin
  FreeAndNil(FTestForm);
end;


{ FindWindowByTitle Tests }

procedure TTestWindow.Test_FindWindowByTitle_NonExistent_ReturnsZero;
VAR
  Handle: HWND;
begin
  Handle:= FindWindowByTitle('This Window Title Does Not Exist 12345');
  Assert.AreEqual(HWND(0), Handle, 'Non-existent title should return 0');
end;


procedure TTestWindow.Test_FindWindowByTitle_PartialMatch_FindsWindow;
VAR
  FormHandle: HWND;
begin
  FormHandle:= FTestForm.Handle;   { Creates the window, titled 'LightSaber Test Window' in Setup }
  Assert.AreEqual(FormHandle, FindWindowByTitle('lightsaber test win', TRUE, FALSE), 'A partial, case-insensitive title must find the test form');
end;


{ FindChildForm Tests }

procedure TTestWindow.Test_FindChildForm_NilParent_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      FindChildForm(nil, 'SomeClass');
    end,
    Exception,
    'Nil parent should raise exception'
  );
end;


procedure TTestWindow.Test_FindChildForm_EmptyClassName_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      FindChildForm(FTestForm, '');
    end,
    Exception,
    'Empty class name should raise exception'
  );
end;


procedure TTestWindow.Test_FindChildForm_NonMDI_ReturnsZero;
VAR
  Handle: THandle;
begin
  { Non-MDI form has no MDI children }
  Handle:= FindChildForm(FTestForm, 'TForm');
  Assert.AreEqual(THandle(0), Handle, 'Non-MDI form should return 0 for child search');
end;


{ KeepOnTop Tests }

procedure TTestWindow.Test_KeepOnTop_NilForm_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      KeepOnTop(TForm(nil), HWND_TOPMOST);
    end,
    Exception,
    'Nil form should raise exception'
  );
end;


procedure TTestWindow.Test_KeepOnTop_ValidForm_SetsAndClearsTopmost;
begin
  KeepOnTop(FTestForm, HWND_TOPMOST);
  Assert.IsTrue(GetWindowLong(FTestForm.Handle, GWL_EXSTYLE) AND WS_EX_TOPMOST <> 0, 'KeepOnTop(HWND_TOPMOST) must make the form topmost');

  KeepOnTop(FTestForm, HWND_NOTOPMOST);
  Assert.IsTrue(GetWindowLong(FTestForm.Handle, GWL_EXSTYLE) AND WS_EX_TOPMOST = 0, 'KeepOnTop(HWND_NOTOPMOST) must clear the topmost flag');
end;


{ MaximizeForm Tests }

procedure TTestWindow.Test_MaximizeForm_NilForm_RaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      MaximizeForm(nil, True);
    end,
    Exception,
    'Nil form should raise exception'
  );
end;


procedure AssertBounds(const Expected, Actual: TRect; const Msg: string);
begin
  Assert.AreEqual(Expected.Left,   Actual.Left,   Msg + ' (Left)');
  Assert.AreEqual(Expected.Top,    Actual.Top,    Msg + ' (Top)');
  Assert.AreEqual(Expected.Right,  Actual.Right,  Msg + ' (Right)');
  Assert.AreEqual(Expected.Bottom, Actual.Bottom, Msg + ' (Bottom)');
end;


{ The forms are never shown: MaximizeForm needs only their window handle. }
procedure TTestWindow.Test_MaximizeForm_OneForm_RestoresBounds;
CONST
  Bounds: TRect = (Left: 100; Top: 100; Right: 500; Bottom: 400);
begin
  FTestForm.BoundsRect:= Bounds;
  MaximizeForm(FTestForm, TRUE);
  Assert.IsFalse(EqualRect(Bounds, FTestForm.BoundsRect), 'Maximized: the form covers its monitor');

  MaximizeForm(FTestForm, FALSE);
  AssertBounds(Bounds, FTestForm.BoundsRect, 'Restored');
end;


{ Two forms maximized one after the other: each must get its own bounds back. }
procedure TTestWindow.Test_MaximizeForm_TwoForms_EachRestoresOwnBounds;
CONST
  BoundsA: TRect = (Left: 100; Top: 100; Right: 500; Bottom: 400);
  BoundsB: TRect = (Left: 200; Top: 150; Right: 700; Bottom: 550);
VAR
  FormB: TForm;
begin
  FormB:= TForm.CreateNew(NIL);
  TRY
    FTestForm.BoundsRect:= BoundsA;
    FormB.BoundsRect:= BoundsB;

    MaximizeForm(FTestForm, TRUE);
    MaximizeForm(FormB, TRUE);
    MaximizeForm(FTestForm, FALSE);
    MaximizeForm(FormB, FALSE);

    AssertBounds(BoundsA, FTestForm.BoundsRect, 'Form A restored');
    AssertBounds(BoundsB, FormB.BoundsRect,     'Form B restored');
  FINALLY
    FreeAndNil(FormB);
  END;
end;


{ A form maximized and freed without a restore leaves nothing behind:
  a new form restored without a maximize keeps its own bounds. }
procedure TTestWindow.Test_MaximizeForm_FreedForm_BoundsNotShared;
CONST
  BoundsOld: TRect = (Left: 100; Top: 100; Right: 500; Bottom: 400);
  BoundsNew: TRect = (Left: 250; Top: 180; Right: 650; Bottom: 520);
VAR
  OldForm, NewForm: TForm;
begin
  OldForm:= TForm.CreateNew(NIL);
  TRY
    OldForm.BoundsRect:= BoundsOld;
    MaximizeForm(OldForm, TRUE);
  FINALLY
    FreeAndNil(OldForm);
  END;

  NewForm:= TForm.CreateNew(NIL);
  TRY
    NewForm.BoundsRect:= BoundsNew;
    MaximizeForm(NewForm, FALSE);
    AssertBounds(BoundsNew, NewForm.BoundsRect, 'New form keeps its own bounds');

    MaximizeForm(NewForm, TRUE);
    MaximizeForm(NewForm, FALSE);
    AssertBounds(BoundsNew, NewForm.BoundsRect, 'New form restored after its own maximize');
  FINALLY
    FreeAndNil(NewForm);
  END;
end;


procedure TTestWindow.Test_MaximizeForm_MaximizedTwice_RestoresTheFirstBounds;
CONST
  Bounds: TRect = (Left: 100; Top: 100; Right: 500; Bottom: 400);
begin
  FTestForm.BoundsRect:= Bounds;

  MaximizeForm(FTestForm, TRUE);
  MaximizeForm(FTestForm, TRUE);
  MaximizeForm(FTestForm, FALSE);

  AssertBounds(Bounds, FTestForm.BoundsRect, 'The bounds from before the first maximize');
end;


{ The form is restored, then the user moves it. A second restore must not bring back the old place. The next maximize stores the new place. }
procedure TTestWindow.Test_MaximizeForm_RestoredTwice_KeepsTheNewPlace;
CONST
  BoundsOld: TRect = (Left: 100; Top: 100; Right: 500; Bottom: 400);
  BoundsNew: TRect = (Left: 250; Top: 180; Right: 650; Bottom: 520);
begin
  FTestForm.BoundsRect:= BoundsOld;
  MaximizeForm(FTestForm, TRUE);
  MaximizeForm(FTestForm, FALSE);
  FTestForm.BoundsRect:= BoundsNew;

  MaximizeForm(FTestForm, FALSE);
  AssertBounds(BoundsNew, FTestForm.BoundsRect, 'After the second restore');

  MaximizeForm(FTestForm, TRUE);
  MaximizeForm(FTestForm, FALSE);
  AssertBounds(BoundsNew, FTestForm.BoundsRect, 'After a new maximize and restore');
end;


procedure TTestWindow.Test_MaximizeForm_RestoresBorderAndStyle;
begin
  { A dialog that stays on top. Maximized twice, because the second call sees a form without border }
  FTestForm.BorderStyle:= bsDialog;
  FTestForm.FormStyle  := fsStayOnTop;
  MaximizeForm(FTestForm, TRUE);
  MaximizeForm(FTestForm, TRUE);
  Assert.IsTrue(FTestForm.BorderStyle = bsNone, 'Maximized: no border');
  MaximizeForm(FTestForm, FALSE);
  Assert.IsTrue(FTestForm.BorderStyle = bsDialog,    'The border of the dialog comes back');
  Assert.IsTrue(FTestForm.FormStyle   = fsStayOnTop, 'The style of the dialog comes back');

  { An ordinary window with scroll bars. A form without border loses AutoScroll }
  FTestForm.FormStyle  := fsNormal;
  FTestForm.BorderStyle:= bsSizeable;
  FTestForm.AutoScroll := TRUE;
  MaximizeForm(FTestForm, TRUE);
  Assert.IsTrue(FTestForm.FormStyle = fsStayOnTop, 'Maximized: on top');
  MaximizeForm(FTestForm, FALSE);
  Assert.IsTrue(FTestForm.BorderStyle = bsSizeable, 'The border of the window comes back');
  Assert.IsTrue(FTestForm.FormStyle   = fsNormal,   'The style of the window comes back');
  Assert.IsTrue(FTestForm.AutoScroll,               'AutoScroll comes back');
end;


procedure TTestWindow.Test_MaximizeForm_RestoreWithoutMaximize_ChangesNothing;
begin
  FTestForm.BorderStyle:= bsDialog;
  FTestForm.FormStyle  := fsStayOnTop;
  FTestForm.AutoScroll := TRUE;
  FTestForm.SetBounds(70, 80, 310, 220);
  MaximizeForm(FTestForm, FALSE);
  Assert.IsTrue(FTestForm.BorderStyle = bsDialog,    'Border');
  Assert.IsTrue(FTestForm.FormStyle   = fsStayOnTop, 'Style');
  Assert.IsTrue(FTestForm.AutoScroll,                'AutoScroll');
  Assert.AreEqual(70,  FTestForm.Left,   'Left');
  Assert.AreEqual(80,  FTestForm.Top,    'Top');
  Assert.AreEqual(310, FTestForm.Width,  'Width');
  Assert.AreEqual(220, FTestForm.Height, 'Height');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestWindow);

end.
