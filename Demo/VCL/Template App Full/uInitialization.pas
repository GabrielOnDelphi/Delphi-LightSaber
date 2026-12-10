UNIT uInitialization;
{=============================================================================================================
   Gabriel Moraru
   2026.10.06
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
   Can be used as template for future applications.

   The trial/license code compiles only when PROTEUS is defined (DCC_Define in the .dproj).
   LightProteus is a private library and does not ship with LightSaber, so no template defines it.
   To turn it on: add PROTEUS to DCC_Define and LightProteus\ProteusSource\ to the unit search path.
--------------------------------------------------------------------------------------------------------------

=============================================================================================================}

INTERFACE

USES
   Winapi.ShellApi, System.SysUtils, Vcl.Forms, LightVcl.Visual.AppDataForm,Vcl.Dialogs, Vcl.Controls;

procedure LateInitialization;

IMPLEMENTATION

USES
  {$IFDEF PROTEUS} chHardID, cpCertificate, {$ENDIF}
  LightCore.Win.Shell, LightVcl.Common.ExecuteShell, LightCore.GuiSettings,
  LightCore.AppData, LightVcl.Visual.AppData, LightVcl.Common.CenterControl, LightVcl.Common.Translate, ciUpdater,
  FormMain, FormUniversalEula, FormSkinsDisk, FormSettings, FormSplashScreen, FormUpdaterNotifier;


procedure LateInitialization;
VAR LicenceStatus: string;                 { Shown in the final caption of the main form. Empty while the licence is in force }
begin
  LicenceStatus:= '';

  { Add your brand here (optional) }
  AppData.CompanyName    := 'BuyTime Ltd';
  AppData.ProductHome    := 'https://GabrielMoraru.com';
  AppData.ProductSupport := 'https://GabrielMoraru.com';
  AppData.ProductUninstal:= 'https://GabrielMoraru.com';

  { Settings }
  { This object is used to store user's GUI settings. They are editable via the TFormSettings.
    However, these settings should be accessible EVEN if the form is not live/created.
    This is a good example of GUI - business logic sepparation. }
  GuiSettings:= TGuiSettings.Create;
  GuiSettings.Load;

  { Skins are NOT loaded here! LoadLastStyle must run BEFORE AppData.CreateMainForm, so it lives in the DPR. See VCL_TemplateFull.dpr and FormSkinsDisk.pas. }

  { Trial/License }
  {$IFDEF PROTEUS}
  { Load the log early othewise it will overwrite the existing text }
  chHardID.HDIDValid:= TRUE;
  MainForm.Proteus.VerboseLogActive:= FileExists(Appdata.AppSysDir+ 'ProteusVerboseLog');
  MainForm.Proteus.ProductName  := AppData.AppName;
  MainForm.Proteus.ProductVers  := AppData.GetVersionInfoMajor;
  MainForm.Proteus.ProductSecret:= 'LightSaberWillBlowYourMind';
  MainForm.Proteus.DefaultKey   := MainForm.Proteus.GenerateTrialKey(3, 'TrialEdition');
  MainForm.Proteus.Initialize;

  if MainForm.Proteus.CurCertif.Demo then
    if MainForm.Proteus.CurCertif.IsTrial
    then LicenceStatus:= 'Trial expired!'
    else LicenceStatus:= 'Licence expired!';     { A paid licence (Rent key) that ended, or an uninstalled one }
  {$ENDIF}

  { Splash screen }
  if NOT AppData.RunningFirstTime
  AND NOT AppData.BetaTesterMode           // It is confusing for the user to see this splash screen when the program starts for the first time AND the "setup" wizard is presented.
  then ShowSplashScreen(15292);            // This number is the filesize of the image (bytes). It is used a protection so the user cannot change it.

  { Minimize to tray. The user's setting must reach the tray icon at start, not only after the Settings form was opened (actSettingsExecute) }
  MainForm.TrayIcon.MinimizeToTray:= AppData.Minimize2Tray;

  { SHOW MAIN WINDOW }                     // Comes after LoadForm()
  if AppData.StartMinim
  then                                     // IF THE APPLICATION WAS MINIMIZED ON CLOSE THEN I MINIMIZE IT ON OPEN or IF IT IS SET IN USER PREFERENCES TO LEAVE MINIMIZED
   begin
     //Application.Minimize;
     MainForm.TrayIcon.PutIconOnlyInTray;  // SYS TRAY ICON. Put the correct icon in systray
   end
  else
   begin
     MainForm.Show;
     MainForm.Update;                       // Let form refresh. Else I get nasty black stripes in playlist

     { Both SetForegroundWindow calls inside this are already disabled in Autopilot builds - see
       TMainForm.FormCreate, which clears TrayIcon.FocusFormOnShow before the first show. }
     MainForm.TrayIcon.PutIconOnlyInTask;   // Restore the app, but don't automatically show its taskbar icon
   end;

  { First run }
  if AppData.RunningFirstTime then
   begin
    // Preparation of the main form
    MainForm.MainFormCaption('Welcome...');
    CenterForm(MainForm);
    MainForm.pgCtrl.ActivePage:= MainForm.tabMain;            // Default page to show

    if NOT AppData.RunningHome then
      begin
        // Desktop shortcuts
        LightCore.Win.Shell.CreateShortcut(AppData.AppName, TRUE);        // OnDesktop
        LightCore.Win.Shell.CreateShortcut(AppData.AppName, FALSE);       // OnStartMenu

        // File association
        AssociateWith('.LightSaber', AppData.AppName, FALSE, TRUE);

        // Welcome page
        if NOT AppData.BetaTesterMode
        then LightVcl.Common.ExecuteShell.ExecuteURL(AppData.ProductWelcome);

        TfrmEULA.ShowAsModal;                     // EULA
        TfrmStyleDisk.ShowAsModal;                 // Choose skin. There is a bug: Form losses modal attribute after applying skin. So, I can call this ONLY at the end of initialization procedure. Even though I can click the main form, the Skins form is still marked as modal.
      end;
   end;

  { Auto updater / Internet news }
  MainForm.MainFormCaption('Starting autoupdater...');
  Updater:= TUpdater.Create(UpdaterDemoURL);
  Updater.URLDownload  := AppData.ProductHome;
  Updater.URLRelHistory:= AppData.ProductHome;
  Updater.CheckForNews;

  MainForm.FontSizeChanged;
  Winapi.ShellApi.DragAcceptFiles(MainForm.Handle, True);     // Accept the dropped files from Windows Explorer
  Application.OnHint:= MainForm.CanShowHint;
  MainForm.MainFormCaption(LicenceStatus);   { The captions above are progress messages. The final one keeps the licence status readable }
end;



end.
