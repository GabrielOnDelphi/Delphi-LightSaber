program VCL_TemplateSimple;

uses
  {$IFDEF DEBUG}FastMM4,{$ENDIF}  
  Vcl.Themes,
  Vcl.Styles,
  Vcl.Forms,
  FormMain in 'FormMain.pas' {frmMain},
  LightVcl.Visual.AppData in '..\..\..\FrameVCL\LightVcl.Visual.AppData.pas',
  LightVcl.Visual.AppDataForm in '..\..\..\FrameVCL\LightVcl.Visual.AppDataForm.pas',
  LightCore.AppData in '..\..\..\LightCore.AppData.pas';

{$R *.res}

begin
  Application.Initialize;                  // Optional. Required by IDE, otherwise the Appearance and Orientation pages do not appear in Project Options.

  AppData:= TAppData.Create('Light Template Simple');
  AppData.CreateMainForm(TfrmMain, asFull);
  AppData.Run;
end.
