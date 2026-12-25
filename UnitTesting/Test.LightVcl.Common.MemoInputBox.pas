unit Test.LightVcl.Common.MemoInputBox;

{=============================================================================================================
   Unit tests for LightVcl.Common.MemoInputBox.pas
   The layout of the input box at 100 %, 150 % and 200 %. The form gets a window handle but is never shown.
   MemoInputQuery itself is not called: it shows a modal window.
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  Vcl.Forms, Vcl.StdCtrls;

type
  [TestFixture]
  TTestMemoInputBox = class
  private
    function newBox(PPI: Integer; OUT Memo: TMemo): TForm;
    function findButton(Form: TForm; const Caption: string): TButton;
    function findLabel(Form: TForm): TLabel;
  public
    { The box is 80 px (memo) and 82 x 27 px (button) at 96 PPI }
    [Test]
    [TestCase('100 percent', '96,80,82,27')]
    [TestCase('150 percent', '144,120,123,41')]
    [TestCase('200 percent', '192,160,164,54')]
    procedure TestSizes_FollowTheScale(PPI, MemoHeight, ButtonWidth, ButtonHeight: Integer);

    [Test]
    [TestCase('100 percent', '96')]
    [TestCase('150 percent', '144')]
    [TestCase('200 percent', '192')]
    procedure TestLayout_NothingOverlapsOrIsCut(PPI: Integer);

    { The box opens on, or is moved to, a monitor with another scale }
    [Test]
    [TestCase('150 to 200 percent', '144,192')]
    [TestCase('150 to 100 percent', '144,96')]
    [TestCase('100 to 200 percent', '96,192')]
    procedure TestOtherMonitor_ScalesOnce(FromPPI, ToPPI: Integer);

    [Test]
    procedure TestValueAndButtons;
  end;

implementation

uses
  System.SysUtils, System.Classes, System.UITypes,
  Vcl.Graphics,
  LightVcl.Common.MemoInputBox;

CONST
  Prompt = 'Type here the text that you want to add to the list. One item per line. Empty lines are ignored.';


function TTestMemoInputBox.newBox(PPI: Integer; OUT Memo: TMemo): TForm;
begin
  Result:= TForm.CreateScaledNew(NIL, PPI);
  BuildMemoInputForm(Result, 'Test box', Prompt, 'Line 1'#13#10'Line 2', 2, Memo);
end;


function TTestMemoInputBox.findButton(Form: TForm; const Caption: string): TButton;
VAR i: Integer;
begin
  for i:= 0 to Form.ControlCount - 1 do
    if (Form.Controls[i] is TButton)
    AND (TButton(Form.Controls[i]).Caption = Caption)
    then EXIT(TButton(Form.Controls[i]));
  Result:= NIL;
  Assert.Fail('No button ' + Caption);
end;


function TTestMemoInputBox.findLabel(Form: TForm): TLabel;
VAR i: Integer;
begin
  for i:= 0 to Form.ControlCount - 1 do
    if Form.Controls[i] is TLabel
    then EXIT(TLabel(Form.Controls[i]));
  Result:= NIL;
  Assert.Fail('No label');
end;


procedure TTestMemoInputBox.TestSizes_FollowTheScale(PPI, MemoHeight, ButtonWidth, ButtonHeight: Integer);
VAR
  Form: TForm;
  Memo: TMemo;
  Button: TButton;
begin
  Form:= newBox(PPI, Memo);
  TRY
    Button:= findButton(Form, 'OK');
    Assert.AreEqual(MemoHeight,   Memo.Height,   'Memo height');
    Assert.AreEqual(ButtonWidth,  Button.Width,  'Button width');
    Assert.AreEqual(ButtonHeight, Button.Height, 'Button height');
    Assert.AreEqual(Form.Font.Height, Button.Font.Height, 'The button uses the font of the form');
    Assert.IsFalse(Form.Visible, 'The box is not shown');
  FINALLY
    FreeAndNil(Form);
  END;
end;


procedure TTestMemoInputBox.TestLayout_NothingOverlapsOrIsCut(PPI: Integer);
VAR
  Form: TForm;
  Memo: TMemo;
  Lbl: TLabel;
  OK, Cancel: TButton;
begin
  Form:= newBox(PPI, Memo);
  TRY
    Lbl   := findLabel(Form);
    OK    := findButton(Form, 'OK');
    Cancel:= findButton(Form, 'Cancel');

    Assert.IsTrue(Lbl.Left + Lbl.Width <= Form.ClientWidth,   'The prompt fits in the width');
    Assert.IsTrue(Lbl.Top + Lbl.Height <= Memo.Top,           'The prompt ends above the memo');
    Assert.IsTrue(Memo.Left + Memo.Width <= Form.ClientWidth, 'The memo fits in the width');
    Assert.IsTrue(Memo.Top + Memo.Height <= OK.Top,           'The memo ends above the buttons');
    Assert.IsTrue(OK.Left + OK.Width <= Cancel.Left,          'The buttons do not overlap');
    Assert.IsTrue(Cancel.Left + Cancel.Width <= Form.ClientWidth,  'The buttons fit in the width');
    Assert.IsTrue(Cancel.Top + Cancel.Height <= Form.ClientHeight, 'The buttons fit in the height');
  FINALLY
    FreeAndNil(Form);
  END;
end;


{ ScaleForPPI does what VCL does when the window arrives on the other monitor (TCustomForm.WMDpiChanged).
  The box must then look like a box that was made for that monitor. One pixel of rounding is allowed }
procedure TTestMemoInputBox.TestOtherMonitor_ScalesOnce(FromPPI, ToPPI: Integer);
VAR
  Moved, Fresh: TForm;
  MovedMemo, FreshMemo: TMemo;
begin
  Fresh:= NIL;
  Moved:= newBox(FromPPI, MovedMemo);
  TRY
    Fresh:= newBox(ToPPI, FreshMemo);

    Moved.ScaleForPPI(ToPPI);

    Assert.IsTrue(Abs(MovedMemo.Height - FreshMemo.Height) <= 1,
      'Memo height ' + IntToStr(MovedMemo.Height) + ', expected ' + IntToStr(FreshMemo.Height));
    Assert.IsTrue(Abs(findButton(Moved, 'OK').Height - findButton(Fresh, 'OK').Height) <= 1,
      'Button height ' + IntToStr(findButton(Moved, 'OK').Height) + ', expected ' + IntToStr(findButton(Fresh, 'OK').Height));
    Assert.IsTrue(Abs(Moved.Font.Height - Fresh.Font.Height) <= 1,
      'Font height ' + IntToStr(Moved.Font.Height) + ', expected ' + IntToStr(Fresh.Font.Height));
    Assert.IsTrue(Abs(MovedMemo.Font.Height - FreshMemo.Font.Height) <= 1,
      'Memo font height ' + IntToStr(MovedMemo.Font.Height) + ', expected ' + IntToStr(FreshMemo.Font.Height));
  FINALLY
    FreeAndNil(Fresh);
    FreeAndNil(Moved);
  END;
end;


procedure TTestMemoInputBox.TestValueAndButtons;
VAR
  Form: TForm;
  Memo: TMemo;
begin
  Form:= newBox(96, Memo);
  TRY
    Assert.AreEqual('Test box', Form.Caption);
    Assert.AreEqual(Prompt, findLabel(Form).Caption);
    Assert.AreEqual('Line 1'#13#10'Line 2', Memo.Text, 'The memo starts with the given value');
    Assert.AreEqual(Integer(mrOk),     Integer(findButton(Form, 'OK').ModalResult));
    Assert.AreEqual(Integer(mrCancel), Integer(findButton(Form, 'Cancel').ModalResult));
  FINALLY
    FreeAndNil(Form);
  END;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestMemoInputBox);

end.
