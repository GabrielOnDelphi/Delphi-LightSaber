UNIT LightVcl.Common.MemoInputBox;

{=============================================================================================================
   2026.01.29
   www.GabrielMoraru.com
==============================================================================================================

   A box in which the user can enter multiline text.
   The entered text is returned in Value.

   Dependencies:
     LightVcl.Common.EllipsisText (for GetAverageCharSize)

=============================================================================================================}

INTERFACE
USES
  Winapi.Windows, System.SysUtils, System.Types,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.Consts, Vcl.Graphics;


function MemoInputQuery(const aCaption, aPrompt: string; VAR Value: string; CONST xScale: Integer= 2): Boolean;  { The smaller xScale the larger the width of the window }

{ Puts the controls of the box on Form. Does not show the form: a unit test checks the layout with it }
procedure BuildMemoInputForm(Form: TForm; const aCaption, aPrompt, Value: string; xScale: Integer; OUT Memo: TMemo);


IMPLEMENTATION

USES LightVcl.Common.EllipsisText;


procedure BuildMemoInputForm(Form: TForm; const aCaption, aPrompt, Value: string; xScale: Integer; OUT Memo: TMemo);
VAR
  lblPrompt: TLabel;
  btnOK, btnCancel: TButton;
  DialogUnits: TPoint;
  ButtonTop, ButtonWidth, ButtonHeight: Integer;

  { VCL scales a control only once, when it gets its Parent. The numbers below are set after that, so they must be scaled here }
  function scaled(Size: Integer): Integer;
  begin
    Result:= MulDiv(Size, Form.PixelsPerInch, 96);
  end;

begin
  Form.Canvas.Font:= Form.Font;
  DialogUnits:= GetAverageCharSize(Form.Canvas);

  Form.BorderStyle:= bsDialog;
  Form.Caption:= ACaption;
  Form.ClientWidth:= MulDiv(180, DialogUnits.X, xScale);
  Form.PopupMode:= pmAuto;
  Form.Position:= poScreenCenter;

  { Prompt label }
  lblPrompt:= TLabel.Create(Form);
  lblPrompt.Parent:= Form;
  lblPrompt.Caption:= APrompt;
  lblPrompt.Left:= scaled(5);
  lblPrompt.Top:= MulDiv(8, DialogUnits.Y, 8);
  lblPrompt.Constraints.MaxWidth:= MulDiv(164, DialogUnits.X, xScale);
  lblPrompt.WordWrap:= TRUE;

  { Memo for text input }
  Memo:= TMemo.Create(Form);
  Memo.Parent:= Form;
  Memo.Left:= lblPrompt.Left;
  Memo.Top:= lblPrompt.Top + lblPrompt.Height + scaled(5);
  Memo.Width:= Form.ClientWidth - Memo.Left - scaled(5);
  Memo.Height:= scaled(80);  { Set explicit height for multiline input }
  Memo.Text:= Value;
  Memo.SelectAll;

  ButtonTop:= Memo.Top + Memo.Height + scaled(15);
  ButtonWidth:= scaled(82);
  ButtonHeight:= scaled(27);

  { OK button }
  btnOK:= TButton.Create(Form);
  btnOK.Parent:= Form;
  btnOK.Caption:= SMsgDlgOK;
  btnOK.ModalResult:= mrOk;
  btnOK.Default:= TRUE;
  btnOK.SetBounds(scaled(16), ButtonTop, ButtonWidth, ButtonHeight);

  { Cancel button }
  btnCancel:= TButton.Create(Form);
  btnCancel.Parent:= Form;
  btnCancel.Caption:= SMsgDlgCancel;
  btnCancel.ModalResult:= mrCancel;
  btnCancel.Cancel:= TRUE;
  btnCancel.SetBounds(scaled(22) + ButtonWidth, ButtonTop, ButtonWidth, ButtonHeight);

  Form.ClientHeight:= btnCancel.Top + btnCancel.Height + scaled(13);
end;


function MemoInputQuery(const ACaption, APrompt: string; VAR Value: string; CONST xScale: Integer= 2): Boolean;
VAR
  Form: TForm;
  Memo: TMemo;
begin
  Result:= FALSE;

  { CreateScaledNew, not Create: a form without a DFM stays at 96 PPI while its font is already at the system DPI (InitDefFontData, Vcl.Graphics.pas).
    When the box then opens on a monitor with another scale, VCL would scale from 96 again (TCustomForm.WMDpiChanged) }
  Form:= TForm.CreateScaledNew(Application);
  TRY
    BuildMemoInputForm(Form, ACaption, APrompt, Value, xScale, Memo);

    if Form.ShowModal = mrOk then
      begin
        Value:= Memo.Text;
        Result:= TRUE;
      end;
  FINALLY
    FreeAndNil(Form);
  END;
end;


end.

