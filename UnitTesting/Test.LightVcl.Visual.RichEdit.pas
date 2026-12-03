unit Test.LightVcl.Visual.RichEdit;

{=============================================================================================================
   Unit tests for LightVcl.Visual.RichEdit.pas
   Tests the TCubicRichEdit component functionality.

   Includes TestInsight support: define TESTINSIGHT in project options.

   TTestCubicRichEditNoWindow creates the window handles but never shows the form: the rich edit scrolls without
   being on screen, and these tests pass when this unit runs alone (measured).
   On a SHOWN form the old scroll tests failed when this unit ran alone ("Expected [50] but got [0]") and passed in
   the whole run. The same bodies pass alone on a hidden form (measured), so the shown form is part of the cause;
   the rest of it is not proven.
   No test touches the clipboard: CopyAll is tested through CopySelection, which the test class overrides.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Classes,
  Winapi.Windows,
  Winapi.Messages,
  Vcl.Forms,
  Vcl.Controls,
  LightVcl.Visual.RichEdit;

type
  { Records what CopyAll hands to the clipboard step, and never touches the clipboard }
  TCopyRecorderRichEdit = class(TCubicRichEdit)
  protected
    procedure CopySelection; override;
  public
    CopiedText: string;
    CopyCount: Integer;
  end;


  { The control on a form that is never shown: the handles exist, but no window comes on screen }
  [TestFixture]
  TTestCubicRichEditNoWindow = class
  private
    FForm: TForm;
    FRichEdit: TCopyRecorderRichEdit;
    FVScrollEventFired: Boolean;
    procedure OnVScrollHandler(Sender: TObject);
    function facts: string;
  public
    [Setup]
    procedure Setup;

    [TearDown]
    procedure TearDown;

    { Basic Tests }
    [Test]
    procedure TestAdd_SimpleText;

    [Test]
    procedure TestAdd_TextWithLineBreaks;

    [Test]
    procedure TestAddFormated_SimpleText;

    [Test]
    procedure TestAddFormated_TextWithNullChar;

    [Test]
    procedure TestAddFormated_TextWithLineBreaks;

    { Line Navigation Tests }
    [Test]
    procedure TestGetCurrentLine_FirstLine;

    [Test]
    procedure TestGetCurrentLine_MiddleLine;

    [Test]
    procedure TestGetFirstVisibleLine_AtTop;

    { Event Tests }
    [Test]
    procedure TestOnVScrollEvent;

    { Copy and scroll Tests }
    [Test]
    procedure TestCopyAll_CopiesTheWholeText;

    [Test]
    procedure TestScrollToBottom;

    [Test]
    procedure TestScrollTo;
  end;

implementation


procedure TTestCubicRichEditNoWindow.OnVScrollHandler(Sender: TObject);
begin
  FVScrollEventFired:= True;
end;


{ Basic Tests }

procedure TTestCubicRichEditNoWindow.TestAdd_SimpleText;
begin
  FRichEdit.Add('Hello World');
  Assert.AreEqual(1, FRichEdit.Lines.Count, 'Should have one line');
  Assert.AreEqual('Hello World', FRichEdit.Lines[0], 'Text should match');
end;


procedure TTestCubicRichEditNoWindow.TestAdd_TextWithLineBreaks;
begin
  { The Add method should replace line breaks with spaces }
  FRichEdit.Add('Line1'#13#10'Line2');
  Assert.AreEqual(1, FRichEdit.Lines.Count, 'Line breaks should be replaced, resulting in one line');
  Assert.AreEqual('Line1 Line2', FRichEdit.Lines[0], 'Line breaks should be replaced with spaces');
end;


procedure TTestCubicRichEditNoWindow.TestAddFormated_SimpleText;
begin
  FRichEdit.AddFormated('Hello World');
  Assert.AreEqual(1, FRichEdit.Lines.Count, 'Should have one line');
  Assert.AreEqual('Hello World', FRichEdit.Lines[0], 'Text should match');
end;


procedure TTestCubicRichEditNoWindow.TestAddFormated_TextWithNullChar;
begin
  { Null characters should be replaced with spaces to avoid TRichEdit bugs }
  FRichEdit.AddFormated('Hello'#0'World');
  Assert.AreEqual(1, FRichEdit.Lines.Count, 'Should have one line');
  Assert.AreEqual('Hello World', FRichEdit.Lines[0], 'Null char should be replaced with space');
end;


procedure TTestCubicRichEditNoWindow.TestAddFormated_TextWithLineBreaks;
begin
  { AddFormated preserves line breaks within the added text.
    Note: TRichEdit.Lines.Add adds as a single logical line but may display wrapped. }
  FRichEdit.AddFormated('Line1');
  FRichEdit.AddFormated('Line2');
  Assert.AreEqual(2, FRichEdit.Lines.Count, 'Should have two lines');
  Assert.AreEqual('Line1', FRichEdit.Lines[0]);
  Assert.AreEqual('Line2', FRichEdit.Lines[1]);
end;


{ Line Navigation Tests }

procedure TTestCubicRichEditNoWindow.TestGetCurrentLine_FirstLine;
begin
  FRichEdit.Lines.Clear;
  FRichEdit.Add('Line 1');
  FRichEdit.Add('Line 2');
  FRichEdit.Add('Line 3');
  FRichEdit.SelStart:= 0; { Position caret at start }
  Assert.AreEqual(0, FRichEdit.GetCurrentLine, 'Caret at start should be on line 0');
end;


procedure TTestCubicRichEditNoWindow.TestGetCurrentLine_MiddleLine;
begin
  FRichEdit.Lines.Clear;
  FRichEdit.Add('Line 1');
  FRichEdit.Add('Line 2');
  FRichEdit.Add('Line 3');
  { Position caret at beginning of line 2 (after 'Line 1' + CRLF) }
  FRichEdit.SelStart:= Length('Line 1') + 2; { +2 for CRLF }
  Assert.AreEqual(1, FRichEdit.GetCurrentLine, 'Caret should be on line 1 (zero-based)');
end;


procedure TTestCubicRichEditNoWindow.TestGetFirstVisibleLine_AtTop;
begin
  FRichEdit.Lines.Clear;
  FRichEdit.Add('Line 1');
  FRichEdit.Add('Line 2');
  FRichEdit.Add('Line 3');
  { When not scrolled, first visible line should be 0 }
  Assert.AreEqual(0, FRichEdit.GetFirstVisibleLine, 'First visible line should be 0 when not scrolled');
end;


{ Event Tests }

procedure TTestCubicRichEditNoWindow.TestOnVScrollEvent;
var
  i: Integer;
begin
  FVScrollEventFired:= False;
  FRichEdit.OnVScroll:= OnVScrollHandler;

  FRichEdit.Lines.Clear;
  for i:= 1 to 100 do
    FRichEdit.Add('Line ' + IntToStr(i));

  { Trigger scroll by sending WM_VSCROLL directly (synchronous) }
  SendMessage(FRichEdit.Handle, WM_VSCROLL, SB_LINEDOWN, 0);

  Assert.IsTrue(FVScrollEventFired, 'OnVScroll event should have fired');
end;


{ TCopyRecorderRichEdit }

procedure TCopyRecorderRichEdit.CopySelection;
begin
  CopiedText:= SelText;
  Inc(CopyCount);
end;


{ TTestCubicRichEditNoWindow }

procedure TTestCubicRichEditNoWindow.Setup;
begin
  FForm:= TForm.CreateNew(nil);
  FForm.Width:= 400;
  FForm.Height:= 300;

  FRichEdit:= TCopyRecorderRichEdit.Create(FForm);
  FRichEdit.Parent:= FForm;
  FRichEdit.Align:= alClient;
  FRichEdit.HandleNeeded;     { Creates the handles of the control and of the form; the form stays hidden }
end;


procedure TTestCubicRichEditNoWindow.TearDown;
begin
  FreeAndNil(FRichEdit);
  FreeAndNil(FForm);
end;


{ The state of the control, for the assertion messages }
function TTestCubicRichEditNoWindow.facts: string;
begin
  Result:= ' [ClientHeight=' + IntToStr(FRichEdit.ClientHeight)
         + ' Lines=' + IntToStr(SendMessage(FRichEdit.Handle, EM_GETLINECOUNT, 0, 0))
         + ' Visible=' + BoolToStr(IsWindowVisible(FRichEdit.Handle), TRUE)
         + ' Class=' + FRichEdit.ClassName + ']';
end;


procedure TTestCubicRichEditNoWindow.TestCopyAll_CopiesTheWholeText;
begin
  FRichEdit.Add('First line');
  FRichEdit.Add('Second line');
  FRichEdit.SelStart:= 3;
  FRichEdit.SelLength:= 2;    { A partial selection, which CopyAll must widen to the whole text }

  FRichEdit.CopyAll;

  Assert.AreEqual(1, FRichEdit.CopyCount, 'CopyAll must copy once');
  Assert.AreEqual('First line'#13'Second line', TrimRight(FRichEdit.CopiedText), 'CopyAll must select the whole text before it copies');
end;


procedure TTestCubicRichEditNoWindow.TestScrollToBottom;
var
  i: Integer;
begin
  for i:= 1 to 100 do
    FRichEdit.Add('Line ' + IntToStr(i));

  { Lines.Add leaves the caret at the end and the view follows the caret, so move both to the top first }
  FRichEdit.SelStart:= 0;
  FRichEdit.Perform(WM_VSCROLL, SB_TOP, 0);
  Assert.AreEqual(0, FRichEdit.GetFirstVisibleLine, 'Precondition: the view is at the top' + facts);

  FRichEdit.ScrollToBottom;
  Application.ProcessMessages;   { ScrollToBottom posts its message }

  Assert.IsTrue(FRichEdit.GetFirstVisibleLine > 50, 'After ScrollToBottom the last of 100 lines must be in view. First visible line: ' + IntToStr(FRichEdit.GetFirstVisibleLine) + facts);
end;


procedure TTestCubicRichEditNoWindow.TestScrollTo;
var
  i: Integer;
begin
  for i:= 1 to 100 do
    FRichEdit.Add('Line ' + IntToStr(i));

  { 100 lines in a 300 pixel form: line 50 can become the top line }
  FRichEdit.SelStart:= 0;
  FRichEdit.ScrollTo(50);
  Assert.AreEqual(50, FRichEdit.GetFirstVisibleLine, 'Line 50 must be the top visible line' + facts);

  { EM_LINESCROLL is relative to the current top line, so a second call must not add up }
  FRichEdit.ScrollTo(20);
  Assert.AreEqual(20, FRichEdit.GetFirstVisibleLine, 'Line 20 must be the top visible line' + facts);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestCubicRichEditNoWindow);

end.
