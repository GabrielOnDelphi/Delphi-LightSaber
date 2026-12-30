unit Test.LightVcl.Common.VclUtils;

{=============================================================================================================
   Unit tests for LightVcl.Common.VclUtils.pas
   Tests VCL utility functions including control positioning, menu handling, and debugging helpers.

   Includes TestInsight support: define TESTINSIGHT in project options.
=============================================================================================================}

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  DUnitX.TestFramework,
  Test.HiddenDesktop,
  System.SysUtils,
  System.Types,
  System.Classes,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.Menus,
  Vcl.ActnList,
  Vcl.ComCtrls,
  Vcl.Graphics,
  Vcl.Imaging.PngImage,
  Vcl.NumberBox,
  Vcl.Samples.Spin;

type
  { Records every Update: V = the control was visible at that moment, h = it was hidden }
  TUpdateRecorder = class(TControl)
  public
    Updates: string;
    procedure Update; override;
  end;

  [TestFixture]
  TTestVclUtils = class
  private
    FTestForm: TForm;
    FPanel: TPanel;
    FButton: TButton;
    FCheckBox1: TCheckBox;
    FCheckBox2: TCheckBox;
    FRadioButton: TRadioButton;
    FPageControl: TPageControl;
    FTabSheet1: TTabSheet;
    FTabSheet2: TTabSheet;
    FMainMenu: TMainMenu;
    FMenuItem: TMenuItem;
    FSubMenuItem: TMenuItem;
    FActionList: TActionList;
    FAction: TAction;
    procedure CleanupControls;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { ShowInheritanceTree Tests }
    [Test]
    procedure TestShowInheritanceTree_ReturnsHierarchy;

    [Test]
    procedure TestShowInheritanceTree_NilRaisesException;

    { ShowControlState Tests }
    [Test]
    procedure TestShowControlState_ReturnsStateString;

    [Test]
    procedure TestShowControlState_NilRaisesException;

    [Test]
    procedure TestShowControlState_NewFlags;

    { ShowComponentState Tests }
    [Test]
    procedure TestShowComponentState_ReturnsStateString;

    [Test]
    procedure TestShowComponentState_Destroying;

    [Test]
    procedure TestShowComponentState_NilRaisesException;

    { CanFocus Tests }
    [Test]
    procedure TestCanFocus_NilReturnsFalse;

    [Test]
    procedure TestCanFocus_VisibleEnabledReturnsTrue;

    [Test]
    procedure TestCanFocus_DisabledReturnsFalse;

    [Test]
    procedure TestCanFocus_InvisibleReturnsFalse;

    [Test]
    procedure TestCanFocus_FrameReturnsTrue;

    [Test]
    procedure TestCanFocus_EmbeddedForm_HiddenTopFormReturnsFalse;

    [Test]
    procedure TestCanFocus_EmbeddedForm_FollowsTheTopForm;

    { SetFocus Tests }
    [Test]
    procedure TestSetFocus_NilNoException;

    { EnableDisable Tests }
    [Test]
    procedure TestEnableDisable_DisablesAllChildren;

    [Test]
    procedure TestEnableDisable_EnablesAllChildren;

    [Test]
    procedure TestEnableDisable_NilRaisesException;

    { ToggleCheckbox Tests }
    [Test]
    procedure TestToggleCheckbox_DisablesWhenBasedOnChecked;

    [Test]
    procedure TestToggleCheckbox_EnablesWhenBasedOnUnchecked;

    [Test]
    procedure TestToggleCheckbox_NilCheckBoxRaisesException;

    [Test]
    procedure TestToggleCheckbox_NilBasedOnRaisesException;

    [Test]
    procedure TestToggleCheckbox_WorksWithRadioButton;

    { PushControlDown Tests }
    [Test]
    procedure TestPushControlDown_PositionsCorrectly;

    [Test]
    procedure TestPushControlDown_NilBottomRaisesException;

    [Test]
    procedure TestPushControlDown_NilTopRaisesException;

    { SetActivePage Tests }
    [Test]
    procedure TestSetActivePage_FindsPageByName;

    [Test]
    procedure TestSetActivePage_ReturnsNilForNonexistent;

    [Test]
    procedure TestSetActivePage_NilPageControlRaisesException;

    [Test]
    procedure TestSetActivePage_EmptyNameRaisesException;

    { RefreshNow Tests }
    [Test]
    procedure TestRefreshNow_NilRaisesException;

    { Double buffering }
    [Test]
    procedure TestVclPropagatesDoubleBufferedToChildren;

    { CreateControl Tests }
    [Test]
    procedure TestCreateControl_CreatesControl;

    [Test]
    procedure TestCreateControl_NilParentRaisesException;

    [Test]
    procedure TestCreateControl_DuplicateName_LeavesNoControl;

    { HasAction Tests }
    [Test]
    procedure TestHasAction_ReturnsFalseForNil;

    [Test]
    procedure TestHasAction_ReturnsFalseWhenNoAction;

    [Test]
    procedure TestHasAction_ReturnsTrueWhenActionAssigned;

    { ActionVisibility Tests }
    [Test]
    procedure TestActionVisibility_ShowsAction;

    [Test]
    procedure TestActionVisibility_HidesAction;

    [Test]
    procedure TestActionVisibility_NilRaisesException;

    { MenuVisibility Tests }
    [Test]
    procedure TestMenuVisibility_ShowsMenuItem;

    [Test]
    procedure TestMenuVisibility_HidesMenuItem;

    [Test]
    procedure TestMenuVisibility_NilRaisesException;

    { AddSubMenu Tests }
    [Test]
    procedure TestAddSubMenu_AddsMenuItem;

    [Test]
    procedure TestAddSubMenu_NilParentRaisesException;

    { RemoveSubmenus Tests }
    [Test]
    procedure TestRemoveSubmenus_RemovesAllSubmenus;

    [Test]
    procedure TestRemoveSubmenus_NilRaisesException;

    { CopyControl2Bitmap Tests }
    [Test]
    procedure TestCopyControl2Bitmap_CreatesBitmap;

    [Test]
    procedure TestCopyControl2Bitmap_NilRaisesException;

    { CopyControl2Png Tests }
    [Test]
    procedure TestCopyControl2Png_CreatesPng;

    { ScrollAppTitle Tests }
    [Test]
    procedure TestScrollAppTitle_ScrollsLeft;

    [Test]
    procedure TestScrollAppTitle_ScrollsRight;

    [Test]
    procedure TestScrollAppTitle_ShortTitleNoChange;

    { ScrollFormCaption Tests }
    [Test]
    procedure TestScrollFormCaption_ScrollsCaption;

    [Test]
    procedure TestScrollFormCaption_NilRaisesException;

    [Test]
    procedure TestScrollFormCaption_ShortCaptionNoChange;

    { BlinkControl Tests }
    [Test]
    procedure TestBlinkControl_NilRaisesException;

    [Test]
    procedure TestBlinkControl_PaintsEveryStep;

    { SetChildVisibility Tests }
    [Test]
    procedure TestSetChildVisibility_SetsVisibility;

    [Test]
    procedure TestSetChildVisibility_NilRaisesException;

    { ValueInLimits Tests }
    [Test]
    procedure TestValueInLimits_SpinEdit;

    [Test]
    procedure TestValueInLimits_NumberBoxWithoutLimits;

    { RichEditLineHeight Tests }
    [Test]
    procedure TestRichEditLineHeight_WholePoints;
  end;

  { The heights of a rich edit and the copy of a client area. Only CopyClientArea_* with [WindowTest] shows its form. }
  [TestFixture]
  TTestRichEditHeights = class
  private
    FForm: TForm;
    FRich: TRichEdit;
    procedure setLines(Count: Integer);
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure TextHeight_OneLine_IsTheLastLineHeight;
    [Test] procedure TextHeight_ThreeLines;
    [Test] procedure TextHeight_WrappedText;
    [Test] procedure TextHeight_ScrolledText_SameHeight;
    [Test] procedure WholeLines_HalfLineIsLeftOut;
    [Test] procedure WholeLines_LastLine_FitsOrNot;
    [Test] procedure WholeLines_BoxLowerThanOneLine_OneLine;
    [Test] procedure CopyClientArea_NilRaisesException;
    [WindowTest] procedure CopyClientArea_ChildWindowsAndNoBorder;
  end;

implementation

uses
  LightVcl.Common.VclUtils;


{ TUpdateRecorder }

procedure TUpdateRecorder.Update;
begin
  inherited Update;
  if Visible
  then Updates:= Updates + 'V'
  else Updates:= Updates + 'h';
end;


{ Sets Form.Visible to TRUE without a window on screen: with csReadingState the VCL creates no window for a visible form (TWinControl.UpdateShowing) }
procedure MakeVisibleWithoutWindow(Form: TForm);
begin
  Form.ControlState:= Form.ControlState + [csReadingState];
  Form.Visible:= TRUE;
  Assert.IsFalse(Form.HandleAllocated, 'Precondition: the form has no window');
end;


procedure TTestVclUtils.Setup;
begin
  FTestForm:= NIL;
  FPanel:= NIL;
  FButton:= NIL;
  FCheckBox1:= NIL;
  FCheckBox2:= NIL;
  FRadioButton:= NIL;
  FPageControl:= NIL;
  FTabSheet1:= NIL;
  FTabSheet2:= NIL;
  FMainMenu:= NIL;
  FMenuItem:= NIL;
  FSubMenuItem:= NIL;
  FActionList:= NIL;
  FAction:= NIL;
end;


procedure TTestVclUtils.TearDown;
begin
  CleanupControls;
end;


procedure TTestVclUtils.CleanupControls;
begin
  FreeAndNil(FAction);
  FreeAndNil(FActionList);
  FreeAndNil(FSubMenuItem);
  FreeAndNil(FMenuItem);
  FreeAndNil(FMainMenu);
  FreeAndNil(FTabSheet2);
  FreeAndNil(FTabSheet1);
  FreeAndNil(FPageControl);
  FreeAndNil(FRadioButton);
  FreeAndNil(FCheckBox2);
  FreeAndNil(FCheckBox1);
  FreeAndNil(FButton);
  FreeAndNil(FPanel);
  FreeAndNil(FTestForm);
end;


{ ShowInheritanceTree Tests }

procedure TTestVclUtils.TestShowInheritanceTree_ReturnsHierarchy;
var
  Result: string;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;

  Result:= ShowInheritanceTree(FButton);

  Assert.IsTrue(Pos('TButton', Result) > 0, 'Should contain TButton');
  Assert.IsTrue(Pos('TControl', Result) > 0, 'Should contain TControl');
  Assert.IsTrue(Pos('TObject', Result) > 0, 'Should contain TObject');
end;


procedure TTestVclUtils.TestShowInheritanceTree_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      ShowInheritanceTree(NIL);
    end,
    Exception);
end;


{ ShowControlState Tests }

procedure TTestVclUtils.TestShowControlState_ReturnsStateString;
var
  Result: string;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;

  Result:= ShowControlState(FButton);

  Assert.IsTrue(Pos('ControlState:', Result) > 0, 'Should contain ControlState prefix');
end;


procedure TTestVclUtils.TestShowControlState_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      ShowControlState(NIL);
    end,
    Exception);
end;


{ The two flags that Delphi 12 added }
procedure TTestVclUtils.TestShowControlState_NewFlags;
var
  Before, After: string;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;

  Before:= ShowControlState(FButton);
  FButton.ControlState:= FButton.ControlState + [csReadingProps, csDPIIsolated];
  After:= ShowControlState(FButton);
  FButton.ControlState:= FButton.ControlState - [csReadingProps, csDPIIsolated];

  Assert.AreEqual(0, Pos('csReadingProps', Before), 'The flag is not set yet: ' + Before);
  Assert.IsTrue(Pos('csReadingProps', After) > 0, 'csReadingProps is missing: ' + After);
  Assert.IsTrue(Pos('csDPIIsolated',  After) > 0, 'csDPIIsolated is missing: '  + After);
end;


{ ShowComponentState Tests }

procedure TTestVclUtils.TestShowComponentState_ReturnsStateString;
var
  Result: string;
begin
  FTestForm:= TForm.CreateNew(NIL);

  Result:= ShowComponentState(FTestForm);

  Assert.IsTrue(Pos('ComponentState:', Result) > 0, 'Should contain ComponentState prefix');
end;


procedure TTestVclUtils.TestShowComponentState_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      ShowComponentState(NIL);
    end,
    Exception);
end;


procedure TTestVclUtils.TestShowComponentState_Destroying;
var
  Component: TComponent;
  Before, After: string;
begin
  Component:= TComponent.Create(NIL);
  TRY
    Before:= ShowComponentState(Component);
    Component.Destroying;               { Sets csDestroying, as the destructor does first }
    After:= ShowComponentState(Component);
  FINALLY
    FreeAndNil(Component);
  END;

  Assert.AreEqual(0, Pos('csDestroying', Before), 'The flag is not set yet: ' + Before);
  Assert.IsTrue(Pos('csDestroying', After) > 0, 'csDestroying is missing: ' + After);
end;


{ CanFocus Tests }

procedure TTestVclUtils.TestCanFocus_NilReturnsFalse;
begin
  Assert.IsFalse(LightVcl.Common.VclUtils.CanFocus(NIL), 'CanFocus(nil) should return False');
end;


procedure TTestVclUtils.TestCanFocus_VisibleEnabledReturnsTrue;
begin
  FTestForm:= TForm.CreateNew(NIL);
  MakeVisibleWithoutWindow(FTestForm);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Visible:= TRUE;
  FButton.Enabled:= TRUE;

  Assert.IsTrue(LightVcl.Common.VclUtils.CanFocus(FButton), 'Visible and enabled button should be focusable');
end;


procedure TTestVclUtils.TestCanFocus_DisabledReturnsFalse;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Visible:= TRUE;
  FButton.Enabled:= FALSE;

  Assert.IsFalse(LightVcl.Common.VclUtils.CanFocus(FButton), 'Disabled button should not be focusable');
end;


procedure TTestVclUtils.TestCanFocus_InvisibleReturnsFalse;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Visible:= FALSE;
  FButton.Enabled:= TRUE;

  Assert.IsFalse(LightVcl.Common.VclUtils.CanFocus(FButton), 'Invisible button should not be focusable');
end;


procedure TTestVclUtils.TestCanFocus_FrameReturnsTrue;
var
  Frame: TFrame;
begin
  FTestForm:= TForm.CreateNew(NIL);
  MakeVisibleWithoutWindow(FTestForm);
  Frame:= TFrame.Create(FTestForm);     { FTestForm frees it }
  Frame.Parent:= FTestForm;
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= Frame;

  Assert.IsTrue(LightVcl.Common.VclUtils.CanFocus(FButton), 'A button on a visible frame of a visible form should be focusable');

  Frame.Enabled:= FALSE;
  Assert.IsFalse(LightVcl.Common.VclUtils.CanFocus(FButton), 'A button on a disabled frame should not be focusable');
end;


{ The main form of a tray program is hidden, and a visible form is embedded in it }
procedure TTestVclUtils.TestCanFocus_EmbeddedForm_HiddenTopFormReturnsFalse;
var
  Embedded: TForm;
begin
  FTestForm:= TForm.CreateNew(NIL);
  Embedded:= TForm.CreateNew(FTestForm);   { FTestForm frees it }
  Embedded.Parent:= FTestForm;
  Embedded.Visible:= TRUE;                 { No window: the form that holds it is hidden }
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= Embedded;
  Assert.IsTrue(FButton.CanFocus, 'Precondition: the CanFocus of the VCL does not test the top form');

  Assert.IsFalse(LightVcl.Common.VclUtils.CanFocus(FButton), 'The top form is hidden, so its button cannot get the focus');
  Assert.WillNotRaiseAny(
    procedure
    begin
      LightVcl.Common.VclUtils.SetFocus(FButton);
    end,
    'SetFocus must not raise "Cannot focus a disabled or invisible window"');
end;


procedure TTestVclUtils.TestCanFocus_EmbeddedForm_FollowsTheTopForm;
var
  Embedded: TForm;
begin
  FTestForm:= TForm.CreateNew(NIL);
  MakeVisibleWithoutWindow(FTestForm);
  Embedded:= TForm.CreateNew(FTestForm);   { FTestForm frees it }
  Embedded.Parent:= FTestForm;
  Embedded.Visible:= TRUE;
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= Embedded;

  Assert.IsTrue(LightVcl.Common.VclUtils.CanFocus(FButton), 'Everything is visible and enabled');

  FTestForm.Enabled:= FALSE;
  Assert.IsFalse(LightVcl.Common.VclUtils.CanFocus(FButton), 'The top form is disabled');
end;


{ SetFocus Tests }

procedure TTestVclUtils.TestSetFocus_NilNoException;
begin
  Assert.WillNotRaiseAny(
    procedure
    begin
      LightVcl.Common.VclUtils.SetFocus(NIL);
    end,
    'SetFocus(nil) should not raise exception');
end;


{ EnableDisable Tests }

procedure TTestVclUtils.TestEnableDisable_DisablesAllChildren;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;

  FButton:= TButton.Create(FPanel);
  FButton.Parent:= FPanel;
  FButton.Enabled:= TRUE;

  FCheckBox1:= TCheckBox.Create(FPanel);
  FCheckBox1.Parent:= FPanel;
  FCheckBox1.Enabled:= TRUE;

  EnableDisable(FPanel, FALSE);

  Assert.IsFalse(FPanel.Enabled, 'Panel should be disabled');
  Assert.IsFalse(FButton.Enabled, 'Button should be disabled');
  Assert.IsFalse(FCheckBox1.Enabled, 'CheckBox should be disabled');
end;


procedure TTestVclUtils.TestEnableDisable_EnablesAllChildren;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;
  FPanel.Enabled:= FALSE;

  FButton:= TButton.Create(FPanel);
  FButton.Parent:= FPanel;
  FButton.Enabled:= FALSE;

  EnableDisable(FPanel, TRUE);

  Assert.IsTrue(FPanel.Enabled, 'Panel should be enabled');
  Assert.IsTrue(FButton.Enabled, 'Button should be enabled');
end;


procedure TTestVclUtils.TestEnableDisable_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      EnableDisable(NIL, TRUE);
    end,
    Exception);
end;


{ ToggleCheckbox Tests }

procedure TTestVclUtils.TestToggleCheckbox_DisablesWhenBasedOnChecked;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FCheckBox1:= TCheckBox.Create(FTestForm);
  FCheckBox1.Parent:= FTestForm;
  FCheckBox1.Checked:= TRUE;
  FCheckBox1.Enabled:= TRUE;

  FCheckBox2:= TCheckBox.Create(FTestForm);
  FCheckBox2.Parent:= FTestForm;
  FCheckBox2.Checked:= TRUE;

  ToggleCheckbox(FCheckBox1, FCheckBox2);

  Assert.IsFalse(FCheckBox1.Enabled, 'CheckBox should be disabled when BasedOn is checked');
  Assert.IsFalse(FCheckBox1.Checked, 'CheckBox should be unchecked when disabled');
end;


procedure TTestVclUtils.TestToggleCheckbox_EnablesWhenBasedOnUnchecked;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FCheckBox1:= TCheckBox.Create(FTestForm);
  FCheckBox1.Parent:= FTestForm;
  FCheckBox1.Enabled:= FALSE;

  FCheckBox2:= TCheckBox.Create(FTestForm);
  FCheckBox2.Parent:= FTestForm;
  FCheckBox2.Checked:= FALSE;

  ToggleCheckbox(FCheckBox1, FCheckBox2);

  Assert.IsTrue(FCheckBox1.Enabled, 'CheckBox should be enabled when BasedOn is unchecked');
end;


procedure TTestVclUtils.TestToggleCheckbox_NilCheckBoxRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FCheckBox2:= TCheckBox.Create(FTestForm);
  FCheckBox2.Parent:= FTestForm;

  Assert.WillRaise(
    procedure
    begin
      ToggleCheckbox(NIL, FCheckBox2);
    end,
    Exception);
end;


procedure TTestVclUtils.TestToggleCheckbox_NilBasedOnRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FCheckBox1:= TCheckBox.Create(FTestForm);
  FCheckBox1.Parent:= FTestForm;

  Assert.WillRaise(
    procedure
    begin
      ToggleCheckbox(FCheckBox1, NIL);
    end,
    Exception);
end;


procedure TTestVclUtils.TestToggleCheckbox_WorksWithRadioButton;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FCheckBox1:= TCheckBox.Create(FTestForm);
  FCheckBox1.Parent:= FTestForm;
  FCheckBox1.Enabled:= TRUE;

  FRadioButton:= TRadioButton.Create(FTestForm);
  FRadioButton.Parent:= FTestForm;
  FRadioButton.Checked:= TRUE;

  ToggleCheckbox(FCheckBox1, FRadioButton);

  Assert.IsFalse(FCheckBox1.Enabled, 'CheckBox should be disabled when RadioButton is checked');
end;


{ PushControlDown Tests }

procedure TTestVclUtils.TestPushControlDown_PositionsCorrectly;
var
  ExpectedTop: Integer;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;
  FPanel.Top:= 100;
  FPanel.Height:= 50;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Top:= 0;

  ExpectedTop:= FPanel.Top + FPanel.Height - 1;
  PushControlDown(FButton, FPanel);

  Assert.AreEqual(ExpectedTop, FButton.Top, 'Button should be positioned below panel');
end;


procedure TTestVclUtils.TestPushControlDown_NilBottomRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;

  Assert.WillRaise(
    procedure
    begin
      PushControlDown(NIL, FPanel);
    end,
    Exception);
end;


procedure TTestVclUtils.TestPushControlDown_NilTopRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;

  Assert.WillRaise(
    procedure
    begin
      PushControlDown(FButton, NIL);
    end,
    Exception);
end;


{ SetActivePage Tests }

procedure TTestVclUtils.TestSetActivePage_FindsPageByName;
var
  ResultTab: TTabSheet;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FPageControl:= TPageControl.Create(FTestForm);
  FPageControl.Parent:= FTestForm;

  FTabSheet1:= TTabSheet.Create(FPageControl);
  FTabSheet1.PageControl:= FPageControl;
  FTabSheet1.Name:= 'TabSheet1';

  FTabSheet2:= TTabSheet.Create(FPageControl);
  FTabSheet2.PageControl:= FPageControl;
  FTabSheet2.Name:= 'TabSheet2';

  ResultTab:= SetActivePage(FPageControl, 'TabSheet2');

  Assert.IsNotNull(ResultTab, 'Should find TabSheet2');
  Assert.AreEqual('TabSheet2', ResultTab.Name, 'Should return correct tab');
  Assert.AreEqual(1, FPageControl.ActivePageIndex, 'Should set active page index');
end;


procedure TTestVclUtils.TestSetActivePage_ReturnsNilForNonexistent;
var
  ResultTab: TTabSheet;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FPageControl:= TPageControl.Create(FTestForm);
  FPageControl.Parent:= FTestForm;

  FTabSheet1:= TTabSheet.Create(FPageControl);
  FTabSheet1.PageControl:= FPageControl;
  FTabSheet1.Name:= 'TabSheet1';

  ResultTab:= SetActivePage(FPageControl, 'NonExistent');

  Assert.IsNull(ResultTab, 'Should return nil for non-existent page');
end;


procedure TTestVclUtils.TestSetActivePage_NilPageControlRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      SetActivePage(NIL, 'SomePage');
    end,
    Exception);
end;


procedure TTestVclUtils.TestSetActivePage_EmptyNameRaisesException;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FPageControl:= TPageControl.Create(FTestForm);
  FPageControl.Parent:= FTestForm;

  Assert.WillRaise(
    procedure
    begin
      SetActivePage(FPageControl, '');
    end,
    Exception);
end;


{ RefreshNow Tests }

procedure TTestVclUtils.TestRefreshNow_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      RefreshNow(NIL);
    end,
    Exception);
end;


{ Double buffering }

{ There is no DoubleBuffer routine to test any more - it was deleted on 2026.08.23 because the VCL already does
  the whole job. This test stays as the proof of that, so nobody re-adds the routine.

  A control copies DoubleBuffered from its parent as long as ParentDoubleBuffered is TRUE, which is the default
  (Vcl.Controls.pas:9367). Writing the property re-broadcasts down the tree:
     SetDoubleBuffered:12224 -> CMDoubleBufferedChanged:12710 -> NotifyControls(CM_PARENTDOUBLEBUFFEREDCHANGED):12713
  and every child then runs CMParentDoubleBufferedChanged:12880, which sets its own property - so the walk recurses.
  It also fires on DFM load (TControl.ReadState:6224) and on re-parenting (TWinControl.InsertControl:10191).

  The two controls the old routine excluded by hand exclude themselves, in their own constructors:
     TCustomRichEdit.Create - DoubleBuffered:= False; ParentDoubleBuffered:= False   (Vcl.ComCtrls.pas:15804)
     TCustomHotKey.Create   - the same two lines                                     (Vcl.ComCtrls.pas:17099)
  ParentDoubleBuffered:= False is what makes the RTL leave them alone. The old routine walked Components[] and wrote
  the property directly, which ignores that flag - that is why it needed an exclusion list and the RTL does not. }
procedure TTestVclUtils.TestVclPropagatesDoubleBufferedToChildren;
var
  NestedEdit: TEdit;
  RichEd    : TRichEdit;
begin
  FTestForm:= TForm.CreateNew(NIL);

  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;

  NestedEdit:= TEdit.Create(FPanel);            { a grandchild of the form, to prove the walk recurses }
  NestedEdit.Parent:= FPanel;

  RichEd:= TRichEdit.Create(FTestForm);
  RichEd.Parent:= FTestForm;

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;

  Assert.IsFalse(TWinControl(FPanel).DoubleBuffered, 'Nothing is buffered before the form asks for it');

  { The single line that replaced the whole loop }
  TWinControl(FTestForm).DoubleBuffered:= TRUE;

  Assert.IsTrue(TWinControl(FPanel).DoubleBuffered,     'The panel must inherit it from the form');
  Assert.IsTrue(TWinControl(NestedEdit).DoubleBuffered, 'It must reach a grandchild too, not only direct children');

  Assert.IsFalse(TWinControl(RichEd).DoubleBuffered, 'TRichEdit opts out in its own constructor and must stay out');

  { A TButton keeps REPORTING FALSE: its CanUseDoubleBuffering override demands DoubleBufferedMode = dbmRequested
    (Vcl.StdCtrls.pas:5748) where TWinControl only offers it as an alternative (Vcl.Controls.pas:12222). The VCL
    keeps OS-themed buttons single-buffered on purpose. Flipping the mode proves the flag was propagated anyway. }
  Assert.IsFalse(TWinControl(FButton).DoubleBuffered, 'A TButton stays out while DoubleBufferedMode is dbmDefault');
  FButton.DoubleBufferedMode:= dbmRequested;
  Assert.IsTrue (TWinControl(FButton).DoubleBuffered, 'dbmRequested must reveal the flag the form already propagated');
end;


{ CreateControl Tests }

procedure TTestVclUtils.TestCreateControl_CreatesControl;
var
  NewControl: TControl;
begin
  FTestForm:= TForm.CreateNew(NIL);

  NewControl:= CreateControl(TButton, 'TestButton', FTestForm, 10, 20, 100, 30);
  TRY
    Assert.IsNotNull(NewControl, 'Control should be created');
    Assert.AreEqual('TestButton', NewControl.Name, 'Name should match');
    Assert.AreEqual(10, NewControl.Left, 'Left should be 10');
    Assert.AreEqual(20, NewControl.Top, 'Top should be 20');
    Assert.AreEqual(100, NewControl.Width, 'Width should be 100');
    Assert.AreEqual(30, NewControl.Height, 'Height should be 30');
    Assert.IsTrue(NewControl.Visible, 'Control should be visible');
  FINALLY
    { Control is owned by FTestForm, no need to free separately }
  END;
end;


procedure TTestVclUtils.TestCreateControl_NilParentRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      CreateControl(TButton, 'TestButton', NIL, 0, 0, 100, 30);
    end,
    Exception);
end;


procedure TTestVclUtils.TestCreateControl_DuplicateName_LeavesNoControl;
begin
  FTestForm:= TForm.CreateNew(NIL);
  CreateControl(TButton, 'TestButton', FTestForm, 10, 20, 100, 30);
  Assert.AreEqual(1, FTestForm.ControlCount, 'Precondition: one control on the form');

  Assert.WillRaise(
    procedure
    begin
      CreateControl(TButton, 'TestButton', FTestForm, 10, 60, 100, 30);
    end,
    EComponentError);

  Assert.AreEqual(1, FTestForm.ControlCount,   'The refused control must not stay on the form');
  Assert.AreEqual(1, FTestForm.ComponentCount, 'The refused control must be freed');
end;


{ HasAction Tests }

procedure TTestVclUtils.TestHasAction_ReturnsFalseForNil;
begin
  Assert.IsFalse(HasAction(NIL), 'HasAction(nil) should return False');
end;


procedure TTestVclUtils.TestHasAction_ReturnsFalseWhenNoAction;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Action:= NIL;

  Assert.IsFalse(HasAction(FButton), 'Button without action should return False');
end;


procedure TTestVclUtils.TestHasAction_ReturnsTrueWhenActionAssigned;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FActionList:= TActionList.Create(FTestForm);
  FAction:= TAction.Create(FActionList);

  FButton:= TButton.Create(FTestForm);
  FButton.Parent:= FTestForm;
  FButton.Action:= FAction;

  Assert.IsTrue(HasAction(FButton), 'Button with action should return True');
end;


{ ActionVisibility Tests }

procedure TTestVclUtils.TestActionVisibility_ShowsAction;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FActionList:= TActionList.Create(FTestForm);
  FAction:= TAction.Create(FActionList);
  FAction.Enabled:= FALSE;
  FAction.Visible:= FALSE;

  ActionVisibility(FAction, TRUE);

  Assert.IsTrue(FAction.Enabled, 'Action should be enabled');
  Assert.IsTrue(FAction.Visible, 'Action should be visible');
end;


procedure TTestVclUtils.TestActionVisibility_HidesAction;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FActionList:= TActionList.Create(FTestForm);
  FAction:= TAction.Create(FActionList);
  FAction.Enabled:= TRUE;
  FAction.Visible:= TRUE;

  ActionVisibility(FAction, FALSE);

  Assert.IsFalse(FAction.Enabled, 'Action should be disabled');
  Assert.IsFalse(FAction.Visible, 'Action should be invisible');
end;


procedure TTestVclUtils.TestActionVisibility_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      ActionVisibility(NIL, TRUE);
    end,
    Exception);
end;


{ MenuVisibility Tests }

procedure TTestVclUtils.TestMenuVisibility_ShowsMenuItem;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FMainMenu:= TMainMenu.Create(FTestForm);
  FMenuItem:= TMenuItem.Create(FMainMenu);
  FMainMenu.Items.Add(FMenuItem);
  FMenuItem.Enabled:= FALSE;
  FMenuItem.Visible:= FALSE;

  MenuVisibility(FMenuItem, TRUE, TRUE);

  Assert.IsTrue(FMenuItem.Enabled, 'MenuItem should be enabled');
  Assert.IsTrue(FMenuItem.Visible, 'MenuItem should be visible');
end;


procedure TTestVclUtils.TestMenuVisibility_HidesMenuItem;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FMainMenu:= TMainMenu.Create(FTestForm);
  FMenuItem:= TMenuItem.Create(FMainMenu);
  FMainMenu.Items.Add(FMenuItem);
  FMenuItem.Enabled:= TRUE;
  FMenuItem.Visible:= TRUE;

  MenuVisibility(FMenuItem, FALSE, FALSE);

  Assert.IsFalse(FMenuItem.Enabled, 'MenuItem should be disabled');
  Assert.IsFalse(FMenuItem.Visible, 'MenuItem should be invisible');
end;


procedure TTestVclUtils.TestMenuVisibility_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      MenuVisibility(NIL, TRUE, TRUE);
    end,
    Exception);
end;


{ AddSubMenu Tests }

procedure TTestVclUtils.TestAddSubMenu_AddsMenuItem;
var
  NewItem: TMenuItem;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FMainMenu:= TMainMenu.Create(FTestForm);
  FMenuItem:= TMenuItem.Create(FMainMenu);
  FMainMenu.Items.Add(FMenuItem);

  NewItem:= AddSubMenu(FMenuItem, 'SubItem', NIL);
  TRY
    Assert.IsNotNull(NewItem, 'SubMenu should be created');
    Assert.AreEqual('SubItem', NewItem.Caption, 'Caption should match');
    Assert.AreEqual(1, FMenuItem.Count, 'Parent should have 1 child');
  FINALLY
    { Item is owned by FMenuItem }
  END;
end;


procedure TTestVclUtils.TestAddSubMenu_NilParentRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      AddSubMenu(NIL, 'Test', NIL);
    end,
    Exception);
end;


{ RemoveSubmenus Tests }

procedure TTestVclUtils.TestRemoveSubmenus_RemovesAllSubmenus;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FMainMenu:= TMainMenu.Create(FTestForm);
  FMenuItem:= TMenuItem.Create(FMainMenu);
  FMainMenu.Items.Add(FMenuItem);

  FSubMenuItem:= TMenuItem.Create(FMenuItem);
  FSubMenuItem.Caption:= 'Sub1';
  FMenuItem.Add(FSubMenuItem);
  FSubMenuItem:= NIL; { Will be freed by RemoveSubmenus }

  var Sub2:= TMenuItem.Create(FMenuItem);
  Sub2.Caption:= 'Sub2';
  FMenuItem.Add(Sub2);

  RemoveSubmenus(FMenuItem);

  Assert.AreEqual(0, FMenuItem.Count, 'Parent should have no children after RemoveSubmenus');
end;


procedure TTestVclUtils.TestRemoveSubmenus_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      RemoveSubmenus(NIL);
    end,
    Exception);
end;


{ CopyControl2Bitmap Tests }

procedure TTestVclUtils.TestCopyControl2Bitmap_CreatesBitmap;
var
  Bmp: TBitmap;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;
  FPanel.Width:= 100;
  FPanel.Height:= 50;

  Bmp:= CopyControl2Bitmap(FPanel);
  TRY
    Assert.IsNotNull(Bmp, 'Bitmap should be created');
    Assert.AreEqual(100, Bmp.Width, 'Bitmap width should match control');
    Assert.AreEqual(50, Bmp.Height, 'Bitmap height should match control');
  FINALLY
    FreeAndNil(Bmp);
  END;
end;


procedure TTestVclUtils.TestCopyControl2Bitmap_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      CopyControl2Bitmap(NIL);
    end,
    Exception);
end;


{ CopyControl2Png Tests }

procedure TTestVclUtils.TestCopyControl2Png_CreatesPng;
var
  Png: TPngImage;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FPanel:= TPanel.Create(FTestForm);
  FPanel.Parent:= FTestForm;
  FPanel.Width:= 100;
  FPanel.Height:= 50;

  Png:= CopyControl2Png(FPanel);
  TRY
    Assert.IsNotNull(Png, 'PNG should be created');
    Assert.AreEqual(100, Integer(Png.Width), 'PNG width should match control');
    Assert.AreEqual(50, Integer(Png.Height), 'PNG height should match control');
  FINALLY
    FreeAndNil(Png);
  END;
end;


{ ScrollAppTitle Tests }

procedure TTestVclUtils.TestScrollAppTitle_ScrollsLeft;
var
  OriginalTitle: string;
begin
  OriginalTitle:= Application.Title;
  TRY
    Application.Title:= 'ABCD';
    ScrollAppTitle(TRUE);
    Assert.AreEqual('BCDA', Application.Title, 'Title should scroll left');
  FINALLY
    Application.Title:= OriginalTitle;
  END;
end;


procedure TTestVclUtils.TestScrollAppTitle_ScrollsRight;
var
  OriginalTitle: string;
begin
  OriginalTitle:= Application.Title;
  TRY
    Application.Title:= 'ABCD';
    ScrollAppTitle(FALSE);
    Assert.AreEqual('DABC', Application.Title, 'Title should scroll right');
  FINALLY
    Application.Title:= OriginalTitle;
  END;
end;


procedure TTestVclUtils.TestScrollAppTitle_ShortTitleNoChange;
var
  OriginalTitle: string;
begin
  OriginalTitle:= Application.Title;
  TRY
    Application.Title:= 'A';
    ScrollAppTitle(TRUE);
    Assert.AreEqual('A', Application.Title, 'Single char title should not change');
  FINALLY
    Application.Title:= OriginalTitle;
  END;
end;


{ ScrollFormCaption Tests }

procedure TTestVclUtils.TestScrollFormCaption_ScrollsCaption;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Caption:= 'ABCD';

  ScrollFormCaption(FTestForm);

  Assert.AreEqual('BCDA', FTestForm.Caption, 'Caption should scroll left');
end;


procedure TTestVclUtils.TestScrollFormCaption_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      ScrollFormCaption(NIL);
    end,
    Exception);
end;


procedure TTestVclUtils.TestScrollFormCaption_ShortCaptionNoChange;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FTestForm.Caption:= 'A';

  ScrollFormCaption(FTestForm);

  Assert.AreEqual('A', FTestForm.Caption, 'Single char caption should not change');
end;


{ BlinkControl Tests }

procedure TTestVclUtils.TestBlinkControl_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      BlinkControl(NIL);
    end,
    Exception);
end;


{ BlinkControl sleeps after each step, so a step without an Update never reaches the screen. The last step needs none: the program paints it after the return. }
procedure TTestVclUtils.TestBlinkControl_PaintsEveryStep;
var
  Control: TUpdateRecorder;
begin
  Control:= TUpdateRecorder.Create(NIL);
  TRY
    BlinkControl(Control);
    Assert.AreEqual('hVhVh', Control.Updates, 'Each change of Visible before a Sleep must be painted');
    Assert.IsTrue(Control.Visible, 'The control must be visible again at the end');
  FINALLY
    FreeAndNil(Control);
  END;
end;


{ SetChildVisibility Tests }

procedure TTestVclUtils.TestSetChildVisibility_SetsVisibility;
begin
  FTestForm:= TForm.CreateNew(NIL);
  FMainMenu:= TMainMenu.Create(FTestForm);
  FMenuItem:= TMenuItem.Create(FMainMenu);
  FMainMenu.Items.Add(FMenuItem);
  FMenuItem.Visible:= TRUE;

  FSubMenuItem:= TMenuItem.Create(FMenuItem);
  FSubMenuItem.Caption:= 'Sub';
  FMenuItem.Add(FSubMenuItem);
  FSubMenuItem.Visible:= TRUE;

  SetChildVisibility(FMenuItem, FALSE);

  Assert.IsFalse(FMenuItem.Visible, 'Parent should be invisible');
  Assert.IsFalse(FSubMenuItem.Visible, 'SubMenuItem should be invisible');
end;


procedure TTestVclUtils.TestSetChildVisibility_NilRaisesException;
begin
  Assert.WillRaise(
    procedure
    begin
      SetChildVisibility(NIL, TRUE, TRUE);
    end,
    Exception);
end;


{ ValueInLimits Tests }

procedure TTestVclUtils.TestValueInLimits_SpinEdit;
var
  Spin: TSpinEdit;
begin
  Spin:= TSpinEdit.Create(NIL);
  try
    Spin.Text:= '500';
    Assert.AreEqual(500, ValueInLimits(Spin), 'MinValue = MaxValue: no limits');

    Spin.MinValue:= 10;
    Spin.MaxValue:= 100;
    Assert.AreEqual(500, Spin.Value, 'Precondition: the box itself did not apply its limits');
    Assert.AreEqual(100, ValueInLimits(Spin), 'Above MaxValue');

    Spin.Text:= '3';
    Assert.AreEqual(10, ValueInLimits(Spin), 'Below MinValue');

    Spin.Text:= '50';
    Assert.AreEqual(50, ValueInLimits(Spin), 'Inside the limits');
  finally
    FreeAndNil(Spin);
  end;
end;


procedure TTestVclUtils.TestValueInLimits_NumberBoxWithoutLimits;
var
  Box: TNumberBox;
begin
  Box:= TNumberBox.Create(NIL);
  try
    Box.Value:= 500;
    Assert.IsTrue(ValueInLimits(Box) = 500, 'Both limits are 0: no limits');
  finally
    FreeAndNil(Box);
  end;
end;


{ RichEditLineHeight Tests }

{ 23 pixels is the distance between two lines measured in a real rich edit. The font itself, 9.6 points, has a height of only 21 }
procedure TTestVclUtils.TestRichEditLineHeight_WholePoints;
var
  Font: TFont;
begin
  Font:= TFont.Create;
  try
    Font.Name:= 'Segoe UI';
    Font.PixelsPerInch:= 120;
    Font.Height:= -16;
    Assert.AreEqual(23, RichEditLineHeight(Font));
  finally
    FreeAndNil(Font);
  end;
end;


{ TTestRichEditHeights }

procedure TTestRichEditHeights.Setup;
begin
  FForm:= TForm.CreateNew(NIL);
  FForm.SetBounds(0, 0, 400, 400);
  FRich:= TRichEdit.Create(FForm);
  FRich.Parent:= FForm;
  FRich.BorderStyle:= bsNone;          { So that the first line starts at 0 }
  FRich.ScrollBars:= ssNone;
  FRich.Font.Name:= 'Segoe UI';
  FRich.Font.Size:= 12;
  FRich.SetBounds(0, 0, 300, 300);
  FRich.HandleNeeded;
end;


procedure TTestRichEditHeights.TearDown;
begin
  FreeAndNil(FForm);
end;


procedure TTestRichEditHeights.setLines(Count: Integer);
var
  i: Integer;
  Text: string;
begin
  Text:= 'Line 1';
  for i:= 2 to Count do
    Text:= Text + #13#10 + 'Line ' + IntToStr(i);
  FRich.Text:= Text;
  Assert.AreEqual<Integer>(Count, SendMessage(FRich.Handle, EM_GETLINECOUNT, 0, 0), 'Precondition: the number of lines');
end;


procedure TTestRichEditHeights.TextHeight_OneLine_IsTheLastLineHeight;
begin
  setLines(1);
  Assert.AreEqual(RichEditLineHeight(FRich.Font), RichEditTextHeight(FRich));
  Assert.AreEqual(50, RichEditTextHeight(FRich, 50));
end;


procedure TTestRichEditHeights.TextHeight_ThreeLines;
begin
  setLines(3);
  Assert.AreEqual(3 * RichEditLineHeight(FRich.Font), RichEditTextHeight(FRich));
  Assert.AreEqual(2 * RichEditLineHeight(FRich.Font) + 50, RichEditTextHeight(FRich, 50));
end;


procedure TTestRichEditHeights.TextHeight_WrappedText;
var Lines: Integer;
begin
  FRich.Text:= 'one two three four five six seven eight nine ten eleven twelve thirteen fourteen fifteen sixteen seventeen';
  Lines:= SendMessage(FRich.Handle, EM_GETLINECOUNT, 0, 0);
  Assert.IsTrue(Lines > 2, 'Precondition: the text wraps, lines: ' + IntToStr(Lines));
  Assert.AreEqual(Lines * RichEditLineHeight(FRich.Font), RichEditTextHeight(FRich));
end;


procedure TTestRichEditHeights.TextHeight_ScrolledText_SameHeight;
begin
  FRich.Height:= 60;
  setLines(20);
  SendMessage(FRich.Handle, EM_LINESCROLL, 0, 7);
  Assert.IsTrue(SendMessage(FRich.Handle, EM_GETFIRSTVISIBLELINE, 0, 0) > 0, 'Precondition: the text is scrolled');
  Assert.AreEqual(20 * RichEditLineHeight(FRich.Font), RichEditTextHeight(FRich));
end;


procedure TTestRichEditHeights.WholeLines_HalfLineIsLeftOut;
var Line: Integer;
begin
  Line:= RichEditLineHeight(FRich.Font);
  FRich.Height:= 2 * Line + Line div 2;
  setLines(5);
  Assert.AreEqual(2 * Line, RichEditWholeLinesHeight(FRich));
end;


procedure TTestRichEditHeights.WholeLines_LastLine_FitsOrNot;
var Line: Integer;
begin
  Line:= RichEditLineHeight(FRich.Font);
  setLines(3);
  FRich.Height:= 10 * Line;
  Assert.AreEqual(3 * Line, RichEditWholeLinesHeight(FRich), 'more room than text');
  FRich.Height:= 3 * Line;
  Assert.AreEqual(3 * Line, RichEditWholeLinesHeight(FRich), 'the text fits exactly');
  FRich.Height:= 3 * Line - 1;
  Assert.AreEqual(2 * Line, RichEditWholeLinesHeight(FRich), 'one pixel is missing');
  Assert.AreEqual(2 * Line + 5, RichEditWholeLinesHeight(FRich, 5), 'a lower last line fits');
end;


procedure TTestRichEditHeights.WholeLines_BoxLowerThanOneLine_OneLine;
begin
  setLines(5);
  FRich.Height:= 5;
  Assert.AreEqual(RichEditLineHeight(FRich.Font), RichEditWholeLinesHeight(FRich));
end;


procedure TTestRichEditHeights.CopyClientArea_NilRaisesException;
var Bitmap: TBitmap;
begin
  Bitmap:= TBitmap.Create;
  try
    Assert.WillRaiseWithMessage(
      procedure
      begin
        CopyClientArea(NIL, Bitmap);
      end, Exception, 'CopyClientArea: Control parameter cannot be nil');
  finally
    FreeAndNil(Bitmap);
  end;
end;


procedure TTestRichEditHeights.CopyClientArea_ChildWindowsAndNoBorder;
var
  Bitmap: TBitmap;
  Panel: TPanel;
begin
  FRich.Visible:= FALSE;
  FForm.Color:= clLime;
  Panel:= TPanel.Create(FForm);
  Panel.Parent:= FForm;
  Panel.ParentBackground:= FALSE;
  Panel.StyleElements:= [];
  Panel.BevelOuter:= bvNone;
  Panel.Color:= clRed;
  Panel.SetBounds(50, 60, 40, 30);
  Bitmap:= TBitmap.Create;
  try
    FForm.Show;
    CopyClientArea(FForm, Bitmap);
    Assert.AreEqual(FForm.ClientWidth,  Bitmap.Width);
    Assert.AreEqual(FForm.ClientHeight, Bitmap.Height);
    Assert.IsTrue(FForm.Height > FForm.ClientHeight, 'Precondition: the form has a border');
    Assert.AreEqual<Integer>(clLime, Bitmap.Canvas.Pixels[0, 0],   'the first pixel of the client area, not the border');
    Assert.AreEqual<Integer>(clLime, Bitmap.Canvas.Pixels[49, 60], 'left of the panel');
    Assert.AreEqual<Integer>(clRed,  Bitmap.Canvas.Pixels[50, 60], 'the child window');

    Panel.Color:= clBlue;              { It waits for a WM_PAINT now }
    CopyClientArea(FForm, Bitmap);
    Assert.AreEqual<Integer>(clBlue, Bitmap.Canvas.Pixels[60, 70], 'the new colour');
  finally
    FreeAndNil(Bitmap);
  end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestVclUtils);
  TDUnitX.RegisterTestFixture(TTestRichEditHeights);

end.
