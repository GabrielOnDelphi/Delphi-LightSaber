program VCL_TemplateMicro;

uses
  {$IFDEF DEBUG}FastMM4, {$ENDIF} // madExcept is a commercial third-party library that does NOT ship with LightSaber.
  
  Vcl.Themes,
  Vcl.Styles,
  MainForm in 'MainForm.pas' {frmMain},
  LightVcl.Visual.AppData in '..\..\..\FrameVCL\LightVcl.Visual.AppData.pas',
  LightVcl.Visual.AppDataForm in '..\..\..\FrameVCL\LightVcl.Visual.AppDataForm.pas',
  LightCore.AppData in '..\..\..\LightCore.AppData.pas',
  Vcl.Forms;

{$R *.res}

begin
  AppData:= TAppData.Create('Light Template Micro');
  AppData.CreateMainForm(TfrmMain, asFull);
  AppData.Run;
end.
