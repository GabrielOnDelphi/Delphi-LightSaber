program VCL_TemplateSimple;

uses
  {$IFDEF DEBUG}FastMM4,{$ENDIF}  
  Vcl.Themes,
  Vcl.Styles,
  Vcl.Forms,
  FormMain in 'FormMain.pas' {frmMain},
  LightVcl.Visual.AppData in '..\..\..\FrameVCL\LightVcl.Visual.AppData.pas',
  LightVcl.Visual.AppDataForm in '..\..\..\FrameVCL\LightVcl.Visual.AppDataForm.pas',
  {$IFDEF AUTOPILOT}
  Autopilot.Bridge.Vcl in '..\..\..\..\Projects AI\Autopilot for Delphi\Source\Bridge\Autopilot.Bridge.Vcl.pas',
  {$ENDIF }
  LightCore.AppData in '..\..\..\LightCore.AppData.pas';

{$R *.res}

begin
  Application.Initialize;                  // Optional. Required by IDE, otherwise the Appearance and Orientation pages do not appear in Project Options.

  AppData:= TAppData.Create('Light Template Simple');
  AppData.CreateMainForm(TfrmMain, asFull);

  {$IFDEF AUTOPILOT}
   Autopilot.Bridge.Vcl.StartBridge;       // Optional: Via Autopilot, Claude can run/debug/test this program for you. For example, <press a button of this program and check the result>. Don't have AUTOPILOT? Undefine $AUTOPILOT or get it from www.GabrielMoraru.com
  {$ENDIF}

  AppData.Run;
end.
