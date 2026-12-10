UNIT MainForm;

{=============================================================================================================
   2026.12
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Use this as a template when you start a new simple application.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls,
  LightVcl.Visual.AppDataForm, Vcl.ExtCtrls;

type
  TfrmMain = class(TLightForm)
    pnlMain: TPanel;
    btnOK: TButton;
    chkBox1: TCheckBox;
    chkBox2: TCheckBox;
    RadioButton1: TRadioButton;
    RadioButton2: TRadioButton;
    lblInfo: TLabel;
  end;


IMPLEMENTATION {$R *.dfm}

end.
