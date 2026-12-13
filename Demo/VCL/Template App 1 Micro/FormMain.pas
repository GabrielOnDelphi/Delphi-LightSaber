UNIT FormMain;

{=============================================================================================================
   2026.12
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Use this as a template when you start a new simple application.
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes,
  Vcl.Graphics, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.StdCtrls, Vcl.ExtCtrls,
  LightVcl.Visual.AppData, LightVcl.Visual.AppDataForm;

type
  TfrmMain = class(TLightForm)
    pnlMain: TPanel;
    mmo: TMemo;
    Panel1: TPanel;
    RadioButton2: TRadioButton;
    RadioButton1: TRadioButton;
    chkBox2: TCheckBox;
    chkBox1: TCheckBox;
    btnOK: TButton;
    procedure btnOKClick(Sender: TObject);
  end;


IMPLEMENTATION {$R *.dfm}


procedure TfrmMain.btnOKClick(Sender: TObject);
begin
  AppData.ShowLogOnError:= TRUE;
  AppData.LogError('This is a demo error :) ');
end;


end.
