unit Test.LightVcl.Visual.Splitter;

{=============================================================================================================
   Unit tests for LightVcl.Visual.Splitter.pas
   How far the user can drag a TCubicSplitter.

   The form is never shown, so no window comes on screen, and no test moves the mouse: the mouse messages are method calls.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Vcl.Forms,
  Vcl.Controls,
  Vcl.ExtCtrls,
  LightVcl.Visual.Splitter;

type
  [TestFixture]
  TTestCubicSplitter = class
  private
    FForm: TForm;
    FPanel: TPanel;
    FSplitter: TCubicSplitter;
    procedure build(aParent: TWinControl; aAlign: TAlign);
    procedure drag(DeltaX, DeltaY: Integer);
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    [Test]
    procedure TestDragRight_StopsAtTheEdge;

    [Test]
    procedure TestDragLeft_PanelOnTheRight_StopsAtTheEdge;

    [Test]
    procedure TestDragDown_StopsAtTheEdge;

    [Test]
    procedure TestDragRight_LeavesRoomForAnotherPanel;

    [Test]
    procedure TestDragRight_HiddenPanelTakesNoRoom;

    [Test]
    procedure TestDragInside_FollowsTheMouse;

    [Test]
    procedure TestDragRight_InScrollBox_NoLimit;

    [Test]
    procedure TestDrag_WindowTooSmall_KeepsMinSize;
  end;

implementation

type
  TSplitterAccess = class(TCubicSplitter);   { Opens the protected mouse methods }


procedure TTestCubicSplitter.Setup;
begin
  FForm:= TForm.CreateNew(NIL);
  FForm.ClientWidth := 400;
  FForm.ClientHeight:= 300;
  FForm.HandleNeeded;                { The VCL aligns the controls of a form only after the form has a window }
  Assert.AreEqual(400, FForm.ClientWidth, 'Test prerequisite');
end;


procedure TTestCubicSplitter.TearDown;
begin
  FreeAndNil(FForm);                 { Frees the controls too }
end;


{ A panel of 100 x 100 pixels at one side of aParent, and a splitter of 3 pixels beside it }
procedure TTestCubicSplitter.build(aParent: TWinControl; aAlign: TAlign);
begin
  FPanel:= TPanel.Create(FForm);
  FPanel.SetBounds(0, 0, 100, 100);
  FPanel.Align := aAlign;
  FPanel.Parent:= aParent;

  FSplitter:= TCubicSplitter.Create(FForm);
  FSplitter.Align:= aAlign;
  case aAlign of
    alLeft  : FSplitter.Left:= 200;                      { The VCL puts the control with the larger Left further from the edge }
    alRight : FSplitter.Left:= 0;
    alTop   : begin FSplitter.Height:= 3; FSplitter.Top:= 200; end;
    alBottom: begin FSplitter.Height:= 3; FSplitter.Top:= 0; end;
  end;
  FSplitter.Parent:= aParent;
end;


procedure TTestCubicSplitter.drag(DeltaX, DeltaY: Integer);
begin
  TSplitterAccess(FSplitter).MouseDown(mbLeft, [ssLeft], 1, 1);
  TSplitterAccess(FSplitter).MouseMove([ssLeft], 1 + DeltaX, 1 + DeltaY);
  TSplitterAccess(FSplitter).MouseUp(mbLeft, [], 1 + DeltaX, 1 + DeltaY);
end;


{ 400 pixels: 396 for the panel, 3 for the splitter, 1 (MinSize) for the rest of the form }
procedure TTestCubicSplitter.TestDragRight_StopsAtTheEdge;
begin
  build(FForm, alLeft);
  Assert.AreEqual(100, FSplitter.Left, 'Test prerequisite: the splitter is beside the panel');
  drag(1000, 0);
  Assert.AreEqual(396, FPanel.Width);
  Assert.AreEqual(396, FSplitter.Left, 'The splitter stays inside the form, so the user can drag it back');
end;


procedure TTestCubicSplitter.TestDragLeft_PanelOnTheRight_StopsAtTheEdge;
begin
  build(FForm, alRight);
  Assert.AreEqual(297, FSplitter.Left, 'Test prerequisite: the splitter is beside the panel');
  drag(-1000, 0);
  Assert.AreEqual(396, FPanel.Width);
  Assert.AreEqual(1, FSplitter.Left, 'The splitter stays inside the form');
end;


procedure TTestCubicSplitter.TestDragDown_StopsAtTheEdge;
begin
  build(FForm, alTop);
  Assert.AreEqual(100, FSplitter.Top, 'Test prerequisite: the splitter is below the panel');
  drag(0, 1000);
  Assert.AreEqual(296, FPanel.Height);
  Assert.AreEqual(296, FSplitter.Top, 'The splitter stays inside the form');
end;


procedure TTestCubicSplitter.TestDragRight_LeavesRoomForAnotherPanel;
var
  Other: TPanel;
begin
  Other:= TPanel.Create(FForm);
  Other.Width := 50;
  Other.Align := alRight;
  Other.Parent:= FForm;
  build(FForm, alLeft);
  drag(1000, 0);
  Assert.AreEqual(346, FPanel.Width, 'The panel on the right keeps its 50 pixels');
end;


procedure TTestCubicSplitter.TestDragRight_HiddenPanelTakesNoRoom;
var
  Other: TPanel;
begin
  Other:= TPanel.Create(FForm);
  Other.Width  := 50;
  Other.Align  := alRight;
  Other.Visible:= FALSE;
  Other.Parent := FForm;
  build(FForm, alLeft);
  drag(1000, 0);
  Assert.AreEqual(396, FPanel.Width);
end;


procedure TTestCubicSplitter.TestDragInside_FollowsTheMouse;
begin
  build(FForm, alLeft);
  FSplitter.AutoSnap:= FALSE;        { With AutoSnap a panel dragged to MinSize snaps to 0 }
  drag(50, 0);
  Assert.AreEqual(150, FPanel.Width);
  drag(-149, 0);
  Assert.AreEqual(1, FPanel.Width, 'MinSize is 1: the panel can be dragged almost closed');
end;


{ The content of a scroll box can be larger than the box: the user scrolls to the splitter }
procedure TTestCubicSplitter.TestDragRight_InScrollBox_NoLimit;
var
  Box: TScrollBox;
begin
  Box:= TScrollBox.Create(FForm);
  Box.Align := alClient;
  Box.Parent:= FForm;
  Box.HandleNeeded;
  build(Box, alLeft);
  Assert.AreEqual(100, FSplitter.Left, 'Test prerequisite: the splitter is beside the panel');
  drag(1000, 0);
  Assert.AreEqual(1100, FPanel.Width);
end;


{ The room between the two panels is smaller than MinSize, so the limit (47 pixels) would be below MinSize }
procedure TTestCubicSplitter.TestDrag_WindowTooSmall_KeepsMinSize;
var
  Other: TPanel;
begin
  Other:= TPanel.Create(FForm);
  Other.Width := 290;
  Other.Align := alRight;
  Other.Parent:= FForm;
  build(FForm, alLeft);
  FSplitter.MinSize:= 60;
  FSplitter.AutoSnap:= FALSE;
  drag(20, 0);
  Assert.AreEqual(60, FPanel.Width);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestCubicSplitter);

end.
