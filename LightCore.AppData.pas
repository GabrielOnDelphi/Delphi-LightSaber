UNIT LightCore.AppData;

{=============================================================================================================
   2026.12.23
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   FEATURES

     TAppDataCore:
       - Get application's %appdata% folder (the folder where you save temporary, app-related and ini files)
       - Get application's command line parameters
       - Force single instance (allow only one instance of your program to run). Second inst sends its command line to the first inst then shuts down
       - Detect if the application is running for the first time on this computer
       - Portable mode: place a 'portable.marker' file next to the EXE to store settings in the EXE folder instead of %AppData%
       - Application self-restart
       - Application self-delete
       - Unattended: When TRUE, nothing is put on screen and no modal call blocks. Set it in a unit test, a console tool, a Windows service or a scheduled job.
                     A script sets it from outside with the command line switch --unattended (MyApp.exe "c:\My file.txt" --unattended). Create reads the switch.
                     Put the switch last: a program that reads ParamStr(1) itself, instead of CommandLinePath, takes a switch in the first place for a file name.
                     A program that parses its command line with TCmdLineParser (LightCore.CmdLine.pas) refuses the switch, unless it registers it with AddFlag(SwitchUnattended, ...).

    Cross-platform ready: stamped 2025.10
 ____________________________________________________________________________________________________________

   HOW TO USE IT

     In the DPR file of your console app replace the code with:

       program MyConsole;
       uses
         FastMM4,
         LightCore.AppData;
       begin
         AppDataCore:= TAppDataCore.Create('MyCoolApp');
         // ... your code ...
         FreeAndNil(AppDataCore);  // Console apps must free it themselves (saves the settings). Only the VCL/FMX descendants are freed automatically (FINALIZATION of LightVcl.Visual.AppData / LightFmx.Common.AppData).
       end.

     For GUI projects see LightVcl.Visual.AppData.pas

=============================================================================================================}

INTERFACE

USES
   System.IOUtils, System.SysUtils,
   LightCore, LightCore.Types, LightCore.INIFile, LightCore.LogRam, LightCore.LogTypes;

CONST
  OpacityMin = 50;     // Lowest TAppDataCore.Opacity. Lower makes the windows hard to see, and 0 makes them invisible. The box spnOpacity in FrameVCL\FormSettingsBase.dfm counts in percent: its Spin.MinValue is 20 %, which gives Opacity 51

TYPE
  THintType = (htOff,                      // Turn off the embedded help system
               htTooltips,                 // Show help as tool-tips
               htStatBar);                 // Show help in status bar

TYPE
  TAutoState = (asUndefined,
                asNone,                    // Don't save the form automatically.
                asPosOnly,                 // Restore form position
                asFull);                   // Restore form position and GUI elements

  TAppDataCore= class(TObject)
  private
    FShowOnError: Boolean;                 // Automatically show the visual log form when warnings/errors are added to the log. This way the user is informed about the problems.
    FHideHint   : Integer;
    FOpacity    : Integer;
    FLastFolder : string;
    FSingleInstClassName: string;          // Used by the Single Instance mechanism.   {Old name: AppWinClassName }
    FRunningFirstTime: Boolean;
    FSettingsLoaded: Boolean;              // TRUE once Create reached the LoadSettings/defaultSettings point. Destroy saves settings ONLY then — a constructor that raised early (e.g. double-create) must not let the auto-called destructor overwrite the INI with zeroed fields.
    class function getAppName: string; static;
    CONST
      Signature: AnsiString= 'AppDataSettings'; { Do not change it! }
      DefaultHomePage= 'https://www.GabrielMoraru.com';
    class VAR FCreated: Boolean;           // Sanity check. Make sure the user did not created this obj twice
    class VAR FPortableMode: Boolean;   // When TRUE, AppDataFolder returns AppFolder (EXE directory) instead of %AppData%. Activated by placing a 'portable.marker' file next to the EXE.
    function  getLastUsedFolder: string;
    procedure setShowOnError(const Value: Boolean);
  protected
    FHintType: THintType;                // How the embedded help is shown: off, as tool-tips or in the status bar
    class VAR FInitializing: Boolean;    // Read it through the Initializing property. Protected, not private: a unit test needs a descendant class to end the initialization and to put it back.
    class VAR FAppName: string;          // Read it through the AppName property. Protected, not private: the INI file lies in a folder named after it (IniFile), so a unit test sets a name of its own through a descendant class to make a form save into a folder the test created, and puts the old name back.

    { The real logging work.
      Protected, not private: the TAppData descendants live in other units (LightVcl.Visual.AppData, LightFmx.Common.AppData) and call these from inside their own methods, where Self is a live object and the global AppDataCore may not be assigned yet - during Create - or may already be NIL - during Destroy. }
    procedure doLogEmptyRow;
    procedure doLogBold  (CONST Msg: string);
    procedure doLogError (CONST Msg: string; PopUp: TLogAutoPop= laAuto);
    procedure doLogHint  (CONST Msg: string);
    procedure doLogImpo  (CONST Msg: string);
    procedure doLogInfo  (CONST Msg: string);
    procedure doLogMsg   (CONST Msg: string);
    procedure doLogVerb  (CONST Msg: string);
    procedure doLogWarn  (CONST Msg: string; PopUp: TLogAutoPop= laAuto);
    procedure doLogClear;

    class procedure applyCmdLine(CONST Params: array of string); static;    // Protected, not private: a unit test passes a command line of its own

    procedure setHideHint(const Value: Integer); virtual;
    procedure setOpacity(const Value: Integer);  virtual;
    procedure loadSettings;     virtual;
    procedure saveSettings;     virtual;
    procedure defaultSettings;  virtual;
    procedure setHintType(const Value: THintType); virtual;
  public
    LastFile: string;           // Last used file. We do nothig with it here but we save/load its value to INI file. The user can use it later.
    RamLog: TRamLog;

    { Product details }
    CompanyName    : string;    // Optional. Used by the 'About' form
    CompanyHome    : WebURL;    // Company's home page
    ProductHome    : WebURL;    // Product's home page
    ProductOrder   : WebURL;    // Product's order page
    ProductSupport : WebURL;    // Product's user manual
    ProductWelcome : WebURL;    // Product's welcome page (gives a short introduction on how the product works).
    ProductUninstal: WebURL;    // Ask user why they uninstalled the product (feedback)

   {--------------------------------------------------------------------------------------------------
      App Single Instance
   --------------------------------------------------------------------------------------------------}
    property  SingleInstClassName: string read FSingleInstClassName;
    {}
    class property Initializing: Boolean read FInitializing;  // Documented in the unit header of LightVcl.Visual.AppData.pas and of LightFmx.Common.AppData.pas
    class procedure EndInitialization;
    class property PortableMode: Boolean read FPortableMode;  // TRUE when 'portable.marker' exists next to EXE. INI and settings are stored next to the EXE instead of %AppData%.
    { TRUE = nobody is at the keyboard, so nothing may be put on screen and nothing may block waiting for a click.
      The message-box routines return their "safe" answer at once and ShowModal is skipped.
      Who should set it: a unit test, a console tool, a Windows service (session 0 - a message box there is invisible AND blocks for ever) and a scheduled job.
      A normal desktop application leaves it FALSE.
      Old name: TEST_MODE. }
    class VAR Unattended: Boolean;

    constructor Create(CONST aAppName: string; CONST WindowClassName: string= ''; MultiThreaded: Boolean= FALSE); virtual;
    procedure  AfterConstruction; override;
    destructor Destroy; override;                            // This is called automatically by "Finalization" in order to call it as late as possible }

   {--------------------------------------------------------------------------------------------------
      User settings
   --------------------------------------------------------------------------------------------------}
    var
      UserPath     : string;           // User defined path where to save (large) files. Useful when the program needs to save large amounts of data that we don't want to put on a SSD drive.
      AutoStartUp  : Boolean;          // Start app at Windows startup

    var
      // These are here so they can be shared with the VCL/FMX variant of AppData
      StartMinim   : Boolean;          // Start minimized. Remmbers application's last state (it was minimized or not)
      Minimize2Tray: Boolean;          // Minimize to tray

   {--------------------------------------------------------------------------------------------------
      App path/name
   --------------------------------------------------------------------------------------------------}
    function CheckSysDir: Boolean;

    class function AppSysDir: string;
    class function IniFile: string;                                          static;
    class function AppFolder: string;                                        static;    // The folder where the exe file is located. Old name: ExeFolder/AppDir
    class function AppDataFolder(ForceDir: Boolean= FALSE): string;          static;
    class function AppDataFolderAllUsers(ForceDir: Boolean = FALSE): string; static;
    class function GetStyleDir: string;                                      static;

    class function ExeShortName:  string;                                    static;
    property LastUsedFolder: string read getLastUsedFolder write FLastFolder;

    class property AppName: string read getAppName;
    property HideHint: Integer read FHideHint write setHideHint;       // Hide hint after x ms. Does nothing here. The child class mush override this
    property HintType: THintType  read FHintType write setHintType;         // How the embedded help is shown: off, as tool-tips or in the status bar
    property Opacity : Integer    read FOpacity  write setOpacity;          // Form opacity, OpacityMin..255 (255 = opaque). The setter clamps the value. Shared with the VCL/FMX variant of AppData: both TAppData override setOpacity to apply it to every open form (FMX: on Windows only)

   {--------------------------------------------------------------------------------------------------
      App Control
   --------------------------------------------------------------------------------------------------}
    procedure Minimize; virtual;
    property  RunningFirstTime: Boolean read FRunningFirstTime;    // Returns true if the application is running for the first time on this computer.

   {--------------------------------------------------------------------------------------------------
      BetaTester tools
   --------------------------------------------------------------------------------------------------}
    class function RunningHome: Boolean;
    function  BetaTesterMode: Boolean;
    function  IsHardCodedExp(Year, Month, Day: word): Boolean;

   {--------------------------------------------------------------------------------------------------
      App Log
   --------------------------------------------------------------------------------------------------}
    { Nobody needs an object to log: TAppDataCore.LogWarn('x') and AppDataCore.LogWarn('x') both work.
      Each one tests the global AppDataCore for NIL itself, so a library routine logs without a guard and a call during shutdown - when the finalization of LightVcl.Visual.AppData / LightFmx.Common.AppData has already set AppDataCore to NIL - does nothing instead of raising.

      STATIC is load-bearing, not decoration.
      Measured on Delphi 13 (compiler version 37.0), Win32 and Win64: a class method WITHOUT static, called through a NIL object reference, reads the class pointer out of that object and raises EAccessViolation at address 0.
      With static there is no hidden Self, so nothing is read and AppDataCore.LogWarn('x') is safe even when AppDataCore is NIL.
      The cost of static is that these can never be virtual. None of them ever was. }
    class procedure LogEmptyRow;                   static;
    class procedure LogBold  (CONST Msg: string);  static;
    class procedure LogError (CONST Msg: string; PopUp: TLogAutoPop= laAuto);  static;   // PopUp = laNever: the log window stays closed, whatever ShowLogOnError says. For code that shows its own message box about the same failure: one window, not two.
    class procedure LogHint  (CONST Msg: string);  static;
    class procedure LogImpo  (CONST Msg: string);  static;
    class procedure LogInfo  (CONST Msg: string);  static;
    class procedure LogMsg   (CONST Msg: string);  static;
    class procedure LogVerb  (CONST Msg: string);  static;
    class procedure LogWarn  (CONST Msg: string; PopUp: TLogAutoPop= laAuto);  static;   // PopUp = laNever: see LogError
    class procedure LogClear;                      static;

    procedure PopUpLogWindow;

    property  ShowLogOnError: Boolean read FShowOnError write setShowOnError;    // Automatically show the visual log form when warnings/errors are added to the log. This way the user is informed about the problems.
  end;



{-------------------------------------------------------------------------------------------------
   Command line
--------------------------------------------------------------------------------------------------}
CONST
  SwitchUnattended = '--unattended';     // Sets TAppDataCore.Unattended when the program starts

function  CommandLinePath: string;                                 overload;
function  CommandLinePath(CONST Params: array of string): string;  overload;    // For unit tests
procedure ExtractPathFromCmdLine(MixedInput: string; OUT Path, Parameters: string);
function  FindCmdLineSwitch(const Switch: string; IgnoreCase: Boolean): Boolean; deprecated 'Use System.SysUtils.FindCmdLineSwitch';
function ExeName: string;

VAR
  AppDataCore: TAppDataCore;    // The global var "AppData" takes over this one in TAppData.Create (both point to the SAME object). GUI apps: freed automatically by the FINALIZATION of LightVcl.Visual.AppData/LightFmx.Common.AppData (which also nils this var). Console apps (no VCL/FMX layer): free it yourself.



IMPLEMENTATION

USES
  System.Math, LightCore.IO, LightCore.TextFile, LightCore.Platform;


{ The parameters of this program, without the EXE path (ParamStr(0)) }
function cmdLineParams: TArray<string>;
VAR i: Integer;
begin
  SetLength(Result, ParamCount);
  for i:= 1 to ParamCount DO
    Result[i-1]:= ParamStr(i);
end;


{ Only sets Unattended, never clears it: without the switch, the value that the program itself has set stays.
  Not System.SysUtils.FindCmdLineSwitch: it strips one switch character only, so it does not find a switch that starts with two. }
class procedure TAppDataCore.applyCmdLine(CONST Params: array of string);
VAR Param: string;
begin
  for Param in Params DO
    if SameText(Param, SwitchUnattended)
    then Unattended:= TRUE;
end;


{-------------------------------------------------------------------------------------------------------------
 Parameters

    AppName
       The AppName is the central part of this class. It is used by IniFile/MessageBox/etc.
       Should contain only I/O-safe characters (so no ? <> * % /).
       It is used to generate the INI file that will store the form position/size.

    WindowClassName - [Optional]
       Used in InstanceRunning to detect if the application is already running, by looking to a form with this Class Name.
       Needed ONLY if you use the Single Instance functionality.
       This string must be unique in the whole computer! No other app is allowed to have this ID.
       If you leave it empty, the aAppName is used. But AppName might not be that unique, or you might want to change it over time.
-------------------------------------------------------------------------------------------------------------}
constructor TAppDataCore.Create(CONST aAppName: string; CONST WindowClassName: string= ''; MultiThreaded: Boolean= FALSE);
begin
  inherited Create;

  { Sanity check via class var. It must come before every write to a class var: a failed second Create must not change the state of the instance that already runs. }
  if FCreated
  then RAISE Exception.Create('Error! AppDataCore already constructed!')
  else FCreated:= TRUE;

  applyCmdLine(cmdLineParams);                     // First, so that nothing below can put a message box on screen when the program was started with --unattended

  FInitializing:= TRUE;                            // Set to FALSE by EndInitialization, which the post-init step of TLightForm calls just BEFORE FormPostInitialize.

  { App name }
  Assert(System.IOUtils.TPath.HasValidPathChars(aAppName, FALSE), 'Invalid characters in AppName'+ aAppName);
  Assert(aAppName > '', 'AppName is empty!');
  FAppName:= aAppName;

  { App single instance }
  if WindowClassName = ''
  then FSingleInstClassName:= aAppName
  else FSingleInstClassName:= WindowClassName;    // We use FSingleInstClassName to identify the window/instance (when we check for an existing instance)

  { Portable mode: store settings next to the EXE instead of %AppData%.
    Activated by placing a 'portable.marker' file in the same folder as the EXE. }
  FPortableMode:= (NOT OsIsMobile) AND FileExists(AppFolder + 'portable.marker');

  AppDataFolder(TRUE);               // Force the creation of AppData folder (or use AppFolder in portable mode).

  { App first run }
  FRunningFirstTime:= NOT FileExists(IniFile);

  { Log }
  { Warning: We cannot use Application.CreateForm here because this will make the Log the main form! }
  Assert(RamLog = NIL, 'Log already created!');  // Call this as soon as possible so it can catch all Log messages generated during app start up. A good place might be in your DPR file before Application.CreateForm(TMainForm, frmMain)
  RamLog:= TRamLog.Create(FShowOnError, NIL, MultiThreaded);
  RamLog.PeriodicSave:= TRUE;   // PeriodicLogSave.logbin belongs to the application log; every other TRamLog keeps it FALSE
  RamLog.OverflowName:= 'LargeLogSave';   // LargeLogSave.logbin belongs to the application log; every other TRamLog gets 'LargeLogSave_<N>'

  { App settings }
  defaultSettings;      // Always, and first: LoadSettings keeps these values for every key the INI does not have.
  if FileExists(IniFile)
  then LoadSettings;
  FSettingsLoaded:= TRUE;  // From here on, Destroy is allowed to save the settings back

  { Product details }
  CompanyName    := 'SciVance';
  CompanyHome    := DefaultHomePage;
  ProductHome    := DefaultHomePage;
  ProductOrder   := DefaultHomePage;
  ProductSupport := DefaultHomePage;
  ProductWelcome := DefaultHomePage;
  ProductUninstal:= DefaultHomePage;
end;

procedure TAppDataCore.AfterConstruction;
begin
  inherited AfterConstruction;
end;

{ This destructor is called automatically from the "Finalization" section.

  Warning:
    At this point the AppData var is already nil because FreeAndNil (called in the finalization section), first puts the var to Nil, then calls the .Free.
    So we need to destroy the Log form here, and not in the Finalization section! }
destructor TAppDataCore.Destroy;
begin
  if FSettingsLoaded            // FALSE when the constructor raised before loading the settings (e.g. 'already constructed'). Saving then would overwrite the INI with zeroed fields.
  then SaveSettings;
  FreeAndNil(RamLog); // Call this as late as possible
  inherited;
end;


class procedure TAppDataCore.EndInitialization;
begin
  FInitializing:= FALSE;
end;


 




{-------------------------------------------------------------------------------------------------------------
   SYSTEM PATHS
--------------------------------------------------------------------------------------------------------------

  GetDocumentsPath
    Returns the path to the directory where user documents are stored.
     * On Windows and OS X, it points to a user-specific, application-agnostic directory.
     * On iOS and Android, it points to an application-specific, user-agnostic directory.
    Example:
      Vista+         -> C:\Users\<USERNAME>\Documents
      OS X           -> /Users/<USERNAME>/Documents
      iOS Device     -> /var/mobile/Containers/Data/Application/<APPLICATION_ID>/Documents
      Android        -> /data/data/<APPLICATION_ID>/files
   _________

  GetHomePath
    Returns either the home path of the user or the application's writable scratch directory or storage.
    You should use GetHomePath to store settings PER USER.

    Windows          -> User specific
    Linux            -> User specific
    OS X             -> User specific
    iOS/Android      -> device-specific & app specific

    Example:
      Vista+         -> C:\Users\<USERNAME>\AppData\Roaming
      OS X           -> /Users/<USERNAME>
      Linux          -> /home/<USERNAME>
      iOS Device     -> /private/var/mobile/Containers/Data/Application/<APPLICATION_ID>
      Android        -> /data/data/<APPLICATION_ID>/files
  _________

 GetPublicPath
   Returns the path to the directory where you can store application data that can be shared with other applications.
   Note:
     In desktop applications, "shared" means "shared between different users".
     In mobile  applications, "shared" means "shared between different applications".

   Windows,                 -> points to a system-wide directory.
   OS X,                    -> points to a user-specific, application-agnostic directory.
   iOS Device,              -> returns an EMPTY string as this directory is currently not supported.
   iOS Simulator & Android  -> points to an application-specific, user-specific directory.

   Example:
     iOS Device      -> N/A               WARNING!
     Vista+          -> C:\ProgramData
     OS X            -> /Users/<USERNAME>/Public
     iOS Simulator   -> /Users/<USERNAME>/Library/Developer/CoreSimulator/Devices/<Device ID>/data/Containers/Data/Application/<APPLICATION_ID>/Public
     Android         -> /storage/emulated/0/Android/data/<APPLICATION_ID>/files
-------------------------------------------------------------------------------------------------------------}

{ Returns the full path to the executable.
  On Android, ParamStr(0) returns the path to the native .so library, which may be empty on some older devices/Delphi versions.
  In that case we construct a synthetic path so that ExtractFilePath / ExtractOnlyName callers still get something usable.
  On desktop, ParamStr(0) always works. }
function ExeName: string;
begin
  Result:= ParamStr(0);
  {$IFDEF ANDROID}
  if Result = ''
  then Result:= TPath.Combine(TPath.GetDocumentsPath, 'app');  { Synthetic fallback so ExtractOnlyName returns 'app' }
  {$ENDIF}
end;


{ Returns ONLY the name of the app (exe name without extension) }
class function TAppDataCore.ExeShortName: string;
begin
  Result:= ExtractOnlyName(ExeName);      // WARNING !!!!!!!!!!!!!!!!!!! On Android, this is not the app name - see ExeName.
end;


{ Returns the folder where the EXE file resides plus one extra folder called 'System'
  The path ended with backslash. Works with UNC paths. Example: c:\Program Files\MyCoolApp\System\ }
class function TAppDataCore.AppSysDir: string;
begin
  Result:= AppFolder+ Trail('System');
end;


{ Check if the System folder exists. If not, we should kill the program! }
function TAppDataCore.CheckSysDir: Boolean;
begin
  Result:= DirectoryExists(AppSysDir);

  if NOT Result
  then doLogError('The program was not properly installed! The "System" folder is missing. Checked in: '+ AppSysDir);
end;


{ Returns the path where we find application's resources (files delivered with the app). The path ends with backslash.
  Works with UNC paths. Example: c:\Program Files\MyCoolApp\

  Android
  On Android these files are not next to the exe file as on Windows.
  They are copied from the APK to /data/data/<APPLICATION_ID>/files
  System.StartUpCopy copies files from the APK/Bundle to Documents }
class function TAppDataCore.AppFolder: string;                                    // Oldname: CurFolder / ExeFolder
begin
  if OsIsMobile
  then Result:= Trail(TPath.GetDocumentsPath)    // GetDocumentsPath is PRIVATE to the application. No permissions are required to Read/Write here.
  else Result:= ExtractFilePath(ExeName);        // On Windows/OSX/Linux, files are strictly next to the executable
end;


{ Returns a folder that is app AND user specific.
  Example: C:\Users\UserName\AppData\Roaming\AppName\
  Cannot be used at design-time because AppName is not set! }
class function TAppDataCore.AppDataFolder(ForceDir: Boolean = FALSE): string;
begin
  Assert(System.IOUtils.TPath.HasValidFileNameChars(AppName, FALSE), 'Invalid chars in AppName: '+ AppName);

  if FPortableMode
  then Result:= AppFolder                       // Portable mode: store settings next to the EXE
  else
  if OsIsMobile
  then Result:= Trail(TPath.GetDocumentsPath)   // Android does not have the concept of "per-user". GetDocumentsPath is the path used by the Deployment Manager.
  else Result:= Trail(TPath.Combine(TPath.GetHomePath, AppName));

  { The failure is deliberately NOT reported.
    This runs from TAppDataCore.Create before RamLog exists and before any form exists, so an exception here would surface as a raw unhandled-exception box with no application name and nothing to log it to.
    Returning a path that could not be created is the lesser evil: the write that follows fails with a message the caller can show. }
  if ForceDir
  then ForceDirectoriesB(Result);
end;


class function TAppDataCore.AppDataFolderAllUsers(ForceDir: Boolean = FALSE): string;
begin
  Assert(TPath.HasValidFileNameChars(AppName, FALSE), 'Invalid chars in AppName: '+ AppName);

  {$IFDEF IOS}
    // On iOS, true 'Public' (shared) storage requires App Groups entitlement. For general non-user data, we fall back to the app's writable Library path.
    Result := Trail(TPath.Combine(TPath.GetLibraryPath, AppName));
  {$ELSE}
    // Windows/Android/Other: Use standard GetPublicPath (which maps to /ProgramData or external storage)
    Result := Trail(TPath.Combine(TPath.GetPublicPath, AppName));
  {$ENDIF}

  { Failure deliberately not reported - see AppDataFolder above for why. }
  if ForceDir
  then ForceDirectoriesB(Result);
end;


class function TAppDataCore.GetStyleDir: string;
begin
  Result:= AppSysDir+ Trail('Skins');
end;

{ Returns the name of the INI file (where we will write application's settings).
  It is based on the name of the application. Example: c:\Documents and Settings\MyName\Application Data\MyApp\MyApp.ini }
class function TAppDataCore.IniFile: string;
begin
  Assert(TPath.HasValidFileNameChars(AppName, FALSE), 'Invalid chars in AppName: '+ AppName);

  Result := TPath.Combine(AppDataFolder, AppName + '.ini');
end;


{ Returns the last folder used when the user opened a LoadFile/SaveFile dialog box.
  This is auto-saved! }
function TAppDataCore.getLastUsedFolder: string;
begin
  if (FLastFolder <> '') and DirectoryExists(FLastFolder)
  then Result:= FLastFolder
  else Result:= GetMyDocuments;   // Empty (never set) or stale path (deleted folder / removed drive) -> My Documents
end;


class function TAppDataCore.getAppName: string;
begin
  Assert(FAppName > '', 'AppName is empty! Ensure TAppDataCore.Create was called.');
  Result:= FAppName;
end;



{-------------------------------------------------------------------------------------------------------------
   APP UTILS
-------------------------------------------------------------------------------------------------------------}

{ Returns true if the application is "home" (in the computer where it was created). This is based on the presence of a DPR file that has the same name as the exe file. }
class function TAppDataCore.RunningHome: Boolean;
begin
  Result:= FileExists(ChangeFileExt(ExeName, '.dpr')) OR FileExists(Trail(AppFolder) + 'RunningHome');
end;


{ Returns true if a file called 'betatester' exists in application's folder or in application's system folder.
  Windows maintains a directory entry cache (part of the NTFS metadata cache / file system cache).
  Once a directory has been read, FileExists resolves from cached metadata in memory - no actual disk I/O. The file doesn't even need to exist; the negative lookup ("file not found") is cached too. }
function TAppDataCore.BetaTesterMode: Boolean;
begin
  Result:= FileExists(AppSysDir+ 'betatester') OR FileExists(AppFolder+ 'betatester');
end;


{ Check if today is past the specified (expiration) date.
  If a file called 'dvolume.bin' exists, then the check is overridden: the file holds the expiration date as a whole TDateTime day number (days since 1899-12-30), in plain text.
  An empty or unreadable file counts as day 0, so the program is expired. }
function TAppDataCore.IsHardCodedExp(Year, Month, Day: word): Boolean;
VAR
   s: string;
   HardCodedDate: TDateTime;
begin
 if FileExists(AppFolder+ 'dvolume.bin')         { If file exists, ignore the date passed as parameter and use the date written in file }
 then
   begin
     s:= StringFromFile(AppFolder+ 'dvolume.bin');
     HardCodedDate:= StrToInt64Def(s, 0);
     Result:= round(HardCodedDate- Date) <= 0;     { For example: 2016-07-18 is 42569. Files written with a millisecond count (3678001053146) are read as days, so they never expire }
   end
 else
   begin
     HardCodedDate:= EncodeDate(Year, Month, Day);
     Result:= round(HardCodedDate- Date) <= 0;
   end;
end;







{-------------------------------------------------------------------------------------------------------------
   TOOLS
   APP COMMAND LINE
-------------------------------------------------------------------------------------------------------------}

{ Returns the path sent as command line param. }
function CommandLinePath: string;
begin
  Result:= CommandLinePath(cmdLineParams);
end;


{ The switch --unattended is skipped, or the program would try to open a file with that name }
function CommandLinePath(CONST Params: array of string): string;
VAR Param: string;
begin
  for Param in Params DO
    if NOT SameText(Param, SwitchUnattended)
    then EXIT(Trim(Param));

  Result:= '';
end;


{ Receives a command line string and extracts the path and parameters separately.
  Handles quoted paths: "C:\My Path\file.exe" -param1 -param2
  Returns Path='C:\My Path\file.exe', Parameters='-param1 -param2' }
procedure ExtractPathFromCmdLine(MixedInput: string; OUT Path, Parameters: string);
VAR i: Integer;
begin
 Assert(Length(MixedInput) > 0, 'Command line length is 0!');

 Path:= '';
 Parameters:= '';
 MixedInput:= Trim(MixedInput);

 if MixedInput = '' then EXIT;

 if MixedInput[1] <> '"'
 then Path:= MixedInput
 else
     // Find closing quote and extract path between quotes
     for i:= 2 to Length(MixedInput) DO
       if MixedInput[i] = '"' then
         begin
      // ToDo: use LightCore.ExtractTextBetween
           Path:= CopyTo(MixedInput, 1+1, i - 1);                   // Exclude the double quotes   { +1 si -1 because we want to exclude "" }
           Parameters:= Trim(System.COPY(MixedInput, i + 1, MaxInt));
           Break;
         end;
end;   { See also: http://delphi.about.com/od/delphitips2007/qt/parse_cmd_line.htm }


function FindCmdLineSwitch(const Switch: string; IgnoreCase: Boolean): Boolean;
begin
  Result:= System.SysUtils.FindCmdLineSwitch(Switch, IgnoreCase);
end;




{-------------------------------------------------------------------------------------------------------------
   LOG - Send messages directly to log window
-------------------------------------------------------------------------------------------------------------}

procedure TAppDataCore.doLogVerb(CONST Msg: string);
begin
  if RamLog <> NIL
  then RamLog.AddVerb(Msg);
end;


procedure TAppDataCore.doLogHint(CONST Msg: string);
begin
  if RamLog <> NIL
  then RamLog.AddHint(Msg);
end;


procedure TAppDataCore.doLogInfo(CONST Msg: string);
begin
  if RamLog <> NIL
  then RamLog.AddInfo(Msg);
end;


procedure TAppDataCore.doLogImpo(CONST Msg: string);
begin
  if RamLog <> NIL
  then RamLog.AddImpo(Msg);
end;


procedure TAppDataCore.doLogWarn(CONST Msg: string; PopUp: TLogAutoPop= laAuto);
begin
  if RamLog <> NIL
  then RamLog.AddWarn(Msg, FALSE, PopUp);
end;


procedure TAppDataCore.doLogError(CONST Msg: string; PopUp: TLogAutoPop= laAuto);
begin
  if RamLog <> NIL
  then RamLog.AddError(Msg, FALSE, PopUp);
end;


procedure TAppDataCore.doLogMsg(CONST Msg: string);
begin
  if RamLog <> NIL
  then RamLog.AddMsg(Msg);
end;


procedure TAppDataCore.doLogBold(CONST Msg: string);
begin
  if RamLog <> NIL
  then RamLog.AddBold(Msg);
end;


procedure TAppDataCore.doLogClear;
begin
  if RamLog <> NIL
  then RamLog.Clear;
end;


procedure TAppDataCore.doLogEmptyRow;
begin
  if RamLog <> NIL
  then RamLog.AddEmptyRow;
end;


{ The public face of the log.
  See the comment on the declarations: each one tests the global for NIL, and each one is static so that a call through a NIL object reference cannot raise. }
class procedure TAppDataCore.LogEmptyRow;
begin
  if AppDataCore <> NIL then AppDataCore.doLogEmptyRow;
end;

class procedure TAppDataCore.LogBold(CONST Msg: string);
begin
  if AppDataCore <> NIL then AppDataCore.doLogBold(Msg);
end;

class procedure TAppDataCore.LogError(CONST Msg: string; PopUp: TLogAutoPop= laAuto);
begin
  if AppDataCore <> NIL then AppDataCore.doLogError(Msg, PopUp);
end;

class procedure TAppDataCore.LogHint(CONST Msg: string);
begin
  if AppDataCore <> NIL then AppDataCore.doLogHint(Msg);
end;

class procedure TAppDataCore.LogImpo(CONST Msg: string);
begin
  if AppDataCore <> NIL then AppDataCore.doLogImpo(Msg);
end;

class procedure TAppDataCore.LogInfo(CONST Msg: string);
begin
  if AppDataCore <> NIL then AppDataCore.doLogInfo(Msg);
end;

class procedure TAppDataCore.LogMsg(CONST Msg: string);
begin
  if AppDataCore <> NIL then AppDataCore.doLogMsg(Msg);
end;

class procedure TAppDataCore.LogVerb(CONST Msg: string);
begin
  if AppDataCore <> NIL then AppDataCore.doLogVerb(Msg);
end;

class procedure TAppDataCore.LogWarn(CONST Msg: string; PopUp: TLogAutoPop= laAuto);
begin
  if AppDataCore <> NIL then AppDataCore.doLogWarn(Msg, PopUp);
end;

class procedure TAppDataCore.LogClear;
begin
  if AppDataCore <> NIL then AppDataCore.doLogClear;
end;


procedure TAppDataCore.setShowOnError(const Value: Boolean);
begin
  FShowOnError:= Value;
  if RamLog <> NIL
  then RamLog.ShowonError:= Value;
end;


procedure TAppDataCore.PopUpLogWindow;
begin
  if RamLog <> NIL
  then RamLog.PopUpWindow;
end;












{--------------------------------------------------------------------------------------------------
   Global settings
--------------------------------------------------------------------------------------------------}

// Hide hint after 'Value' ms. Does nothing here. The child class must override this
procedure TAppDataCore.setHideHint(const Value: Integer);
begin
  FHideHint:= Value;
end;


{ Store form opacity, clamped to OpacityMin..255. The value can come from a hand-edited or damaged INI file: 0 made every window invisible, and a value above 255 raised ERangeError in a Debug VCL build (TForm.AlphaBlendValue is a Byte).
  The VCL and the FMX TAppData override this to apply it to the open forms. }
procedure TAppDataCore.setOpacity(const Value: Integer);
begin
  FOpacity:= EnsureRange(Value, OpacityMin, 255);
end;


// Store hint type. VCL/FMX descendants override this to update the UI
procedure TAppDataCore.setHintType(const Value: THintType);
begin
  FHintType:= Value;
end;


// No-op in core. VCL/FMX descendants override this to minimize the main form
procedure TAppDataCore.Minimize;
begin
  // Does nothing in core - GUI descendants override this
end;


{ Saves application settings to the INI file. Called automatically in Destroy. }
procedure TAppDataCore.SaveSettings;
begin
  var IniFileObj:= TIniFileEx.Create('AppData Settings', Self.IniFile);
  try
    IniFileObj.Write('AutoStartUp'   , AutoStartUp);
    IniFileObj.Write('StartMinim'    , StartMinim);
    IniFileObj.Write('Minimize2Tray' , Minimize2Tray);
    IniFileObj.Write('Opacity'       , Opacity);
    IniFileObj.Write('ShowOnError'   , FShowOnError);
    IniFileObj.Write('HintStyle'     , Ord(HintType));
    IniFileObj.Write('HideHint'      , HideHint);
    IniFileObj.Write('LastFile'      , LastFile);
    IniFileObj.Write('LastFolder'    , FLastFolder);
    IniFileObj.Write('UserPath'      , UserPath);

    IniFileObj.DeleteKey('AppData Settings', 'HintType');   // Dead key, written by the versions before 2026.09 - see LoadSettings. DeleteKey ignores the result of WritePrivateProfileString, so a missing key or a read-only INI cannot raise here (TIniFile.DeleteKey in c:\Delphi\Delphi 13\source\rtl\common\System.IniFiles.pas).
  finally
    FreeAndNil(IniFileObj);
  end;
end;


{ Loads application settings from the INI file.
  Called during construction if INI file exists, AFTER defaultSettings.
  The fallback of every key is the value already in the field - the one defaultSettings put there.
  So a key missing from an INI written by an older version gets the same value as a fresh install.

  The INI key of HintType is 'HintStyle', not 'HintType'.
  INI files written before 2026.09 may hold HintType=0 written by a hard-coded htOff fallback that drifted from defaultSettings, and that 0 cannot be told apart from a user who really switched the hints off.
  The new name is in no old INI, so every user gets the default (tooltips) back once, and anyone who wants them off simply switches them off again.
  SaveSettings deletes the dead 'HintType' key.
  This is the only key whose INI name differs from its property name. }
procedure TAppDataCore.LoadSettings;
begin
  var IniFileObj:= TIniFileEx.Create('AppData Settings', Self.IniFile);
  try
    AutoStartUp   := IniFileObj.Read('AutoStartUp'        , AutoStartUp);
    StartMinim    := IniFileObj.Read('StartMinim'         , StartMinim);
    Minimize2Tray := IniFileObj.Read('Minimize2Tray'      , Minimize2Tray);
    Opacity       := IniFileObj.Read('Opacity'            , Opacity);
    FShowOnError  := IniFileObj.Read('ShowOnError'        , FShowOnError);
    VAR HintStyle := IniFileObj.Read('HintStyle', Ord(HintType));
    if (HintStyle >= Ord(Low(THintType))) AND (HintStyle <= Ord(High(THintType)))
    then HintType:= THintType(HintStyle)                                // A cast does not range-check
    else doLogWarn('Invalid HintStyle '+ IntToStr(HintStyle)+ ' in '+ IniFile+ '. The default is used.');
    HideHint      := IniFileObj.Read('HideHint'           , HideHint);
    LastFile      := IniFileObj.Read('LastFile'           , LastFile);
    FLastFolder   := IniFileObj.Read('LastFolder'         , FLastFolder);
    UserPath      := IniFileObj.Read('UserPath'           , UserPath);

    // Apply loaded setting to RamLog (it was created before LoadSettings)
    if RamLog <> NIL
    then RamLog.ShowonError:= FShowOnError;
  finally
    FreeAndNil(IniFileObj);
  end;
end;


{ Default program settings. The ONLY list of defaults: Create calls this before LoadSettings, which keeps these values for the keys the INI does not have.
  Hint: Use LightSaber\Demo\VCL\Template App Full\FormSettings.pas to give user access to these settings }
procedure TAppDataCore.DefaultSettings;
begin
  HideHint     := 4000;                      // Hide hint after x ms.
  AutoStartUp  := FALSE;
  StartMinim   := FALSE;
  Minimize2Tray:= TRUE;
  HintType     := htTooltips;
  Opacity      := 253;
  UserPath     := AppDataFolder;
  LastFile     := '';
  FLastFolder  := '';
  ShowLogOnError:= TRUE;                     // Property setter also syncs RamLog (already created at this point).
end;


end.
