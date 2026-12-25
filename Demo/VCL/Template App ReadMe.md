This shows you how to use the LightSaber library.
I use it as a template for all my applications.

[Micro] (folder Template App 1 Micro)
The Micro example shows you what you can achieve with the minimal amount of code:
 * Automatically save GUI's state on program shutdown (form position on screen, checkbox state, etc)
 * Automatically restore GUI's state on program startup.

[Simple] (folder Template App 2 Simple)
Additional to the above example, this example has only a few lines of extra code:
 * Proper code initialization (in FormPostInitialize instead of FormCreate)
 * Create a desktop shortcut for your application 
 * Associate your application with a file type/file extension, so your application starts automatically when someone double-clicks that file type in Explorer
 * Shows the BetaTesterMode capabilities
 * Show strings in the program's caption while still always showing the program's name and version.
 
[Full] (folder Template App 3 Full)
 Demonstrates even more of LightSaber's capabilities (but not even by far all):
 * Translate the GUI in multiple languages
 * Program news (Check website for news and display news) 
 * Program self update (check website for new versions)
 * User-selectable skins
 * Automatic logging
 * Automatically pop up the log on warnings and errors
 * Settings form - inherited from the library form FrameVCL\FormSettingsBase.pas (System, Help and Interface tabs); the demo adds only its "User defined" tab.
   In your own program, inherit from TfrmSettingsBase too: do not copy the base form. Rules in the header of FormSettingsBase.pas.
 * Settings file of the application - TGuiSettings, a descendant of TAppSettings (LightCore.AppSettings.pas). For your own settings, write a small descendant of TAppSettings: do not copy LightCore.GuiSettings.pas.
 * Convert the program to paid Trial/Shareware (via the private Proteus library - off by default; define PROTEUS and add the LightProteus folder to the search path to turn it on) 
 * Minimize to system tray (via external library) 
 * Single instance
 * Home page/Branding

Build configurations (all three templates)
 * Debug: no optimizations, all safety checks on.
 * PreRelease: optimized, with range checks, overflow checks and assertions on. Ship this one first.
 * Release: optimized, without range checks, overflow checks and assertions. Ship it when the version is proven stable.
No configuration links madExcept (a commercial library). To have crash reports in your own program, add madExcept to it.

Autopilot (Simple, Full and the FMX templates)
The Debug configuration defines AUTOPILOT, which links the Autopilot bridge: with it, an AI can click, read and test the running program.
Don't have Autopilot? Remove AUTOPILOT from the Debug defines, or get it from https://github.com/GabrielOnDelphi/Autopilot-for-Delphi
The Micro template has no Autopilot, to stay at a minimum of code.

Automatically restoring the GUI
A word of warning about this. In a well written program, the business logic should not be kept in the GUI. Any settings should not be read from the checkboxes of the GUI/form but from INI files or (much, much) better, binary objects. TfrmSettings.CreateFormModal is a good example of how to do this.

Therefore, automatically saving and restoring the GUI (checkboxes, radio boxes, etc.) is not fully recommended and though simple and (extremely) time-efficient and cool, should be done only for simple forms! 

This is not a problem of the LightSaber library - this has to do with proper application architecture. 



Programs with nobody at the keyboard (console tool, Windows service, scheduled job)
Set TAppDataCore.Unattended:= TRUE right after AppData is created, before the first form.
With it TRUE, the LightSaber message-box routines return their safe answer at once and ShowModal is
skipped, so nothing can block waiting for a click. Without it, a modal box in a Windows service is
invisible - a service runs in session 0 - and blocks for ever.

  AppData:= TAppData.Create('MyService', 'MyServiceWndClass');
  TAppDataCore.Unattended:= TRUE;
