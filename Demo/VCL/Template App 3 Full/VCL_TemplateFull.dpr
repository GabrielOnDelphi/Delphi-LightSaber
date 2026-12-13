program VCL_TemplateFull;

uses
  {$IFDEF DEBUG}
  FastMM4,
  {$ENDIF }
  Vcl.Themes,
  Vcl.Styles,
  Vcl.Forms,
  ciUpdater in '..\..\..\ciUpdater.pas',
  ciUpdaterRec in '..\..\..\ciUpdaterRec.pas',
  FormMain in 'FormMain.pas' {frmMain},
  FormSettings in 'FormSettings.pas' {frmSettings},
  FrameLogDemo in 'FrameLogDemo.pas' {FrameLog: TFrame},
  FormSkinsDisk in '..\..\..\FrameVCL\FormSkinsDisk.pas' {FormStyleDisk},
  FormSettingsBase in '..\..\..\FrameVCL\FormSettingsBase.pas' {frmSettingsBase},
  FormTranslatorIniEditor in '..\..\..\FrameVCL\AutoTranslator\FormTranslatorIniEditor.pas',
  FormTranslDeepL in '..\..\..\FrameVCL\AutoTranslator\FormTranslDeepL.pas',
  FormTranslEditor in '..\..\..\FrameVCL\AutoTranslator\FormTranslEditor.pas',
  FormTranslSelector in '..\..\..\FrameVCL\AutoTranslator\FormTranslSelector.pas',
  LightCore.AppData in '..\..\..\LightCore.AppData.pas',
  LightVcl.TranslatorAPI in '..\..\..\FrameVCL\AutoTranslator\LightVcl.TranslatorAPI.pas',
  LightVcl.Visual.AppData in '..\..\..\FrameVCL\LightVcl.Visual.AppData.pas',
  uInitialization in 'uInitialization.pas',
  {$IFDEF AUTOPILOT}
  Autopilot.Bridge.Vcl in '..\..\..\..\Projects AI\Autopilot for Delphi\Source\Bridge\Autopilot.Bridge.Vcl.pas',
  {$ENDIF }
  TextTrayIcon in '..\..\..\External\TrayIcon\TextTrayIcon.pas',
  LightVcl.Visual.SpinEdit in '..\..\..\FrameVCL\LightVcl.Visual.SpinEdit.pas';

{$R *.res}

begin
  Application.Initialize;                   // Required by IDE, otherwise the Appearance and Orientation pages do not appear in Project Options.
  
  CONST AppName= 'Light Template Full';     // Absolutelly critical if you use the SaveForm/LoadForm functionality. This string will be used as the name of the INI file.
  CONST SingleInstClassName= 'LightTemplateFull.SingleInstance';  // Window class name of the main form. Must be unique to this app: a second instance finds the first one by it. Pass '' to allow several instances.

  AppData:= TAppData.Create(AppName, SingleInstClassName, FALSE);

  if AppData.InstanceRunning
  then
    AppData.ResurrectInstance(ParamStr(1))   // Send our command line to the running instance and bring it to front (TfrmMain.WMCopyData). This instance then closes.
  else
   begin
     LoadLastStyle('Light AmethystKamri.vsf'); // Skins. MUST run BEFORE CreateMainForm - LoadLastStyle raises if the main form already exists.s Applying a style with the main form alive leaks its TMainMenuBarStyleHook (AV on the next menu click) and replaces the form's window handle. See FormSkinsDisk.pas.

     Application.MainFormOnTaskbar:= FALSE;    // FALSE: the taskbar button belongs to the hidden TApplication window, not to the main form. The tray icon (TCoolTrayIcon) needs this to remove the taskbar button while the app sits in the tray; PutIconOnlyInTray asserts it. Must come after TAppData.Create, which sets TRUE.
     AppData.CreateMainForm(TfrmMain, frmMain, asFull);

     {$IFDEF AUTOPILOT}
      Autopilot.Bridge.Vcl.StartBridge;        // Optional: Via Autopilot, Claude can run/debug/test this program for you. For example, <press a button of this program and check the result>. Don't have AUTOPILOT? Undefine $AUTOPILOT or get it from www.GabrielMoraru.com
     {$ENDIF}

     AppData.Run;
   end;
end.
