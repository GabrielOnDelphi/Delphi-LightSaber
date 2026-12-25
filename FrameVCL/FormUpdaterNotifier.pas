UNIT FormUpdaterNotifier;
{-------------------------------------------------------------------------------------------------------------
   2026.10.03
   www.GabrielMoraru.com

   Show info and updates about a commercial program.

-------------------------------------------------------------------------------------------------------------

   THIS FORM IS USED BY MULTIPLE PROGRAMS.
   Do not localize it for a specific program!

   How to use it:
       1. At startup, create the global Updater (ciUpdater.pas) and start the timed check:
            Updater:= TUpdater.Create(UpdaterDemoURL);
            Updater.URLDownload:= AppData.ProductHome;
            Updater.CheckForNews;      // Checks after Updater.Delay seconds, only if Updater.When allows it
          Or in one call: TUpdater.InitAndCheck(NewsURL, ProductURL, OnConnectError).
       2. Open this form from a menu: AppData.CreateFormModal(TFrmUpdater).
          While it is open, it takes over the five Updater events; FormDestroy gives the host's handlers back.
          Open it modal, never with Show: only one window may be open at a time, because all of them share the events of the one global Updater.

   Note:
        TUpdater never creates this form.
        A startup check without OnHasNews/OnConnectError handlers shows nothing on screen.
        To show the news at startup, the host assigns Updater.OnHasNews and opens this form there.

   See "ciUpdater.pas" for details.
-------------------------------------------------------------------------------------------------------------}

//ToDo: Add the news to a list of news. This way the user will also see previous news, in case he missed them. Also allow me to clear that list.

INTERFACE
{$DENYPACKAGEUNIT ON} {Prevents unit from being placed in a package. https://docwiki.embarcadero.com/RADStudio/Alexandria/en/Packages_(Delphi)#Naming_packages }

USES
  System.SysUtils, System.Classes, Vcl.Forms, LightVcl.Visual.AppDataForm,Vcl.StdCtrls, Vcl.Controls, Vcl.ExtCtrls, Vcl.ComCtrls,
  LightCore, ciUpdater, LightVcl.Visual.RichLog, LightVcl.Visual.RichLogTrack, FormUpdaterSettings, FormUpdaterRecEditor;

CONST
  UpdaterDemoURL = 'https://www.GabrielMoraru.com/uploads/OnlineNews_Template.ini'; { For demo purposes }

TYPE
  TFrmUpdater = class(TLightForm)
    Log              : TRichLog;
    PageCtrl         : TPageControl;
    btnBinFile       : TButton;
    btnCheckDelay    : TButton;
    btnCheckManually : TButton;
    btnCheckToday    : TButton;
    btnIsTimeToCheck : TButton;
    btnNewVersFound  : TButton;
    btnSettings      : TButton;
    Button1          : TButton;
    inetWhatsNew     : TLabel;
    lblDownload      : TLabel;
    lblConnectError  : TLabel;
    lblStatus        : TLabel;
    lblVersion       : TLabel;
    Panel1           : TPanel;
    Panel2           : TPanel;
    Panel3           : TPanel;
    pnlBottom        : TPanel;
    tabDemo          : TTabSheet;
    tabNews          : TTabSheet;
    tabRecEditor     : TTabSheet;
    LogVerb          : TRichLogTrckbr;
    procedure btnBinFileClick       (Sender: TObject);
    procedure btnCheckDelayClick    (Sender: TObject);
    procedure btnCheckManuallyClick (Sender: TObject);
    procedure btnCheckTodayClick    (Sender: TObject);
    procedure btnIsTimeToCheckClick (Sender: TObject);
    procedure btnNewVersFoundClick  (Sender: TObject);
    procedure btnSettingsClick      (Sender: TObject);
    procedure lblDownloadClick      (Sender: TObject);
    procedure inetWhatsNewClick     (Sender: TObject);
    procedure OnConnectError        (Sender: TObject; Msg: string);
    procedure OnHasNews             (Sender: TObject);
    procedure OnNoNews              (Sender: TObject);
    procedure OnUpdateEnd           (Sender: TObject);
    procedure OnUpdateStart         (Sender: TObject);
    procedure FormCreate            (Sender: TObject);
    procedure FormDestroy           (Sender: TObject);
    procedure FormClose             (Sender: TObject; var Action: TCloseAction);
  private
    HostEvents: RUpdaterEvents;   { The handlers that the host program had set on the Updater before this form set its own. FormDestroy gives them back. }
    procedure PopulateNews;
    procedure AddNewsBody(CONST Body: string);  public
    procedure ShowDemoTab;
 end;


IMPLEMENTATION  {$R *.DFM}

USES
   Vcl.Graphics, LightVcl.Visual.RichLogUtils, LightCore.Colors, LightCore.AppData, LightVcl.Visual.AppData, LightVcl.Common.System, LightVcl.Common.ExecuteShell;


{ The version of the running program with all four numbers (9.55.1.2), as NewVersionFound needs it.
  TAppData.GetVersionInfo drops the build number by default, and CompareVersions counts a missing number as 0,
  so a running 9.55.1.2 compared as 9.55.1.0 and NewVersionFound said TRUE for the version the user already runs.
  'N/A' when the exe has no version resource, the text that TAppData.GetVersionInfo gives then. }
function RunningVersion: string;
begin
  Result:= GetFileVersionFull(Application.ExeName);
  if Result = ''
  then Result:= 'N/A';
end;



{--------------------------------------------------------------------------------------------------
   FORM CONSTRUCTOR

   The caller needs to call manually LoadForm(FrmUpdater).
   This is necessary when I need to set the form as fsMDIChild. LoadForm needs to be called after fsMDIChild
--------------------------------------------------------------------------------------------------}
procedure TFrmUpdater.FormCreate(Sender: TObject);
begin
  Assert(Updater <> NIL);
  Assert(lblVersion.Transparent= True);         { Needed for compatibility with VCL skins }

  { Setup events. Keep the handlers of the host program, to give them back on close. }
  HostEvents.ReadFrom(Updater);
  Updater.OnUpdateStart  := OnUpdateStart;
  Updater.OnNoNews       := OnNoNews;
  Updater.OnHasNews      := OnHasNews;
  Updater.OnConnectError := OnConnectError;
  Updater.OnUpdateEnd    := OnUpdateEnd;

  { GUI. Hide the link labels when the caller didn't supply a URL — matches FMX twin behavior
    in FrameFMX\FormUpdaterNotifier and avoids showing broken clickable links to end users. }
  lblDownload .Visible   := Updater.URLDownload   <> '';
  inetWhatsNew.Visible   := Updater.URLRelHistory <> '';
  lblConnectError.Caption:= 'The last check for news failed.';   { The Updater does not keep the error text. OnConnectError writes the real one }
  lblConnectError.Visible:= Updater.ConnectionError;

  PopulateNews;
end;


procedure TFrmUpdater.FormDestroy(Sender: TObject);
begin
 { Disconnect updater from the form: give it back the handlers of the host program. Guard against the host app
   freeing Updater before this form (shutdown-order hazard) — matches the FMX twin in FrameFMX\FormUpdaterNotifier. }
 if Updater <> NIL
 then HostEvents.WriteTo(Updater);
end;


procedure TFrmUpdater.FormClose(Sender: TObject; VAR Action: TCloseAction);
begin
  Action:= caFree;
  //frmSettings.Container.Parent:= frmSettings;   { We need to move the container back on its original form, in order to let that form to correctly save its children }
end;


procedure TFrmUpdater.ShowDemoTab;
begin
  tabDemo.TabVisible:= TRUE;
  tabRecEditor.TabVisible:= TRUE;
  LogVerb.Visible:= TRUE;
  LogVerb.Verbosity:= lvrVerbose;
end;







{--------------------------------------------------------------------------------------------------
   MANUALY CHECK FOR NEWS
--------------------------------------------------------------------------------------------------}
procedure TFrmUpdater.btnCheckManuallyClick(Sender: TObject);
begin
 Log.Clear;
 Log.AddVerb('Forced GetNews');

 btnCheckManually.Enabled:= FALSE;                 { Don't let user to close the form until the HTTP thread returns something (even an error). Else, I get an acces violation in THttpThread.Create }
 LightVcl.Common.System.CursorBusy;                                       { Check for news }
 TRY
   Updater.GetNews;
   if NOT Updater.HasNews
   then PopulateNews;       { With news, GetNews already ran OnHasNews, which shows them }
 FINALLY
  btnCheckManually.Enabled:= TRUE;
  CursorNotBusy;
 END;
end;



{--------------------------------------------------------------------------------------------------
   SHOW "NEW VERSION FOUND"
--------------------------------------------------------------------------------------------------}

procedure TFrmUpdater.PopulateNews;
begin     //clr
 { Show version }
 lblVersion.Caption:= 'You are running version '+ RunningVersion
                +CRLF+'Online version is '+ Updater.NewsRec.AppVersion;

 if Updater.NewsRec.CriticalUpd
 then lblVersion.Caption:= lblVersion.Caption+ CRLF+ 'CRITICAL UPDATE!';

 Log.AddMsg(Updater.NewsRec.NewsHeadline+ CRLF);
 AddNewsBody(Updater.NewsRec.NewsBody);

 { Show new version in red }
 if Updater.NewVersionFound(RunningVersion) then
  begin
   { Show as label }
   lblVersion.Color:= clRedFade;
   lblVersion.StyleElements:= [];
   lblVersion.Transparent:= FALSE;
  end;
end;


{ One log entry per line of the body.
  TRichLog cuts an entry taller than its page (LightVcl.Visual.RichLog.pas, header section "Virtual scrolling"), and a news body can be longer than the page.
  An empty line becomes an empty row. }
procedure TFrmUpdater.AddNewsBody(CONST Body: string);
VAR
   Line: string;
   BodyLines: TStringList;
begin
 BodyLines:= TStringList.Create;
 TRY
   BodyLines.Text:= Body;          { Splits at CRLF, LF and CR }
   for Line in BodyLines do
     if Line = ''
     then Log.AddEmptyRow
     else Log.AddMsg(Line);
 FINALLY
   FreeAndNil(BodyLines);
 END;
end;


{--------------------------------------------------------------------------------------------------
   DEMO
--------------------------------------------------------------------------------------------------}
procedure TFrmUpdater.btnCheckTodayClick(Sender: TObject);
begin
 PageCtrl.ActivePage:= tabNews;

 Log.Clear;
 Log.AddVerb('CheckForNews, When = cwHours, Delay = 1 s');

 Updater.Delay:= 1; { 1 seconds delay }
 Updater.When:= cwHours;

 if NOT Updater.IsTimeToCheckAgain
 then Log.AddInfo('Already checked for news today.');

 Updater.CheckForNews;
end;


procedure TFrmUpdater.btnIsTimeToCheckClick(Sender: TObject);
begin
 Log.Clear;
 Log.AddInfo('Last succesful check for updates: '+ DateTimeToStr(Updater.LastUpdate));
 PageCtrl.ActivePage:= tabNews;

 if Updater.IsTimeToCheckAgain
 then Log.AddInfo('IsTimeToCheckAgain: Yes')
 else Log.AddInfo('IsTimeToCheckAgain: No');
end;


procedure TFrmUpdater.btnNewVersFoundClick(Sender: TObject);
begin
 if Updater.NewVersionFound(RunningVersion)
 then Log.AddInfo('NewVersionFound')
 else Log.AddInfo('No NewVersionFound');

 PageCtrl.ActivePage:= tabNews;
end;


procedure TFrmUpdater.btnCheckDelayClick(Sender: TObject);
begin
 Log.Clear;
 Log.AddInfo('CheckForNews, When = cwStartUp, Delay = 1 s');
 PageCtrl.ActivePage:= tabNews;

 Updater.Delay:= 1; { 1 seconds delay }
 Updater.When:= cwStartUp;
 Updater.CheckForNews;
end;






{--------------------------------------------------------------------------------------------------
   EVENTS
--------------------------------------------------------------------------------------------------}
procedure TFrmUpdater.OnUpdateEnd(Sender: TObject);
begin
 Log.AddVerb('End updater');
end;


procedure TFrmUpdater.OnUpdateStart(Sender: TObject);
begin
 lblConnectError.Visible:= FALSE;
 lblStatus.Visible:= TRUE;
 lblStatus.StyleElements:= [seBorder];       { Our own colors, until OnNoNews gives them back to the skin }
 lblStatus.Transparent:= FALSE;
 lblStatus.Color:= clOrange;                 { Background color (VCL Skins paint over Font.Color, so we tint the bkg) }
 lblStatus.Caption:= 'Checking for news...';
 lblStatus.Visible:= TRUE;
 lblStatus.Refresh;                          { A blocking operation follows so we need to update this control to let user know that the update started }
 Log.AddVerb(lblStatus.Caption);
end;


procedure TFrmUpdater.OnHasNews(Sender: TObject);
begin
 lblStatus.Visible:= TRUE;
 lblStatus.Transparent:= FALSE;
 lblStatus.Color:= clLimeDark;                     { Background color (lime) }
 lblStatus.Font.Color:= clBlueNight;                { Font color (blue) — both set so VCL Skins don't repaint over us }
 lblStatus.Caption:= 'We have news for you!';
 Log.AddImpo('We have news for you!');

 { Always show "new version available" if the user has an old version! }
 PopulateNews;

 if Updater.ForceNewsFound
 then lblStatus.Caption:= lblStatus.Caption+ ' (BT: Forced)';

 Assert(FormStyle<> fsMDIChild);

 { Announce that we check for news so the user will know why the GUI freezes }
 if Visible
 then Show     { Cannot make a visible window modal! }
 else ShowModal;
end;



procedure TFrmUpdater.OnNoNews(Sender: TObject);
begin
 lblStatus.Visible:= TRUE;
 lblStatus.Transparent:= TRUE;
 lblStatus.StyleElements:= [seFont, seClient, seBorder];   { The label is transparent now, so its text needs the color of the skin: without seFont the VCL draws it in Font.Color, dark on a dark skin }
 lblStatus.Font.Color:= clWindowText;                      { Without a skin: OnHasNews may have left it blue }
 lblStatus.Caption:= 'No news today.';
end;



procedure TFrmUpdater.OnConnectError(Sender: TObject; Msg: string);
begin
 lblConnectError.Caption:= Msg;
 lblConnectError.Visible:= TRUE;
 lblStatus.Visible:= FALSE;
 Log.AddError(Msg);

 if Visible
 then Show     { Cannot make a visible window modal! }
 else ShowModal;
end;














{--------------------------------------------------------------------------------------------------
   GUI
--------------------------------------------------------------------------------------------------}
procedure TFrmUpdater.btnSettingsClick(Sender: TObject);
begin
  TfrmUpdaterSettings.CreateModal;
end;


procedure TFrmUpdater.lblDownloadClick(Sender: TObject);
begin
  ExecuteURL(Updater.URLDownload);
end;


procedure TFrmUpdater.inetWhatsNewClick(Sender: TObject);
begin
  ExecuteURL(Updater.URLRelHistory);
end;


procedure TFrmUpdater.btnBinFileClick(Sender: TObject);
begin
  TfrmRecEditor.CreateFormModal;   { Generate the BIN file that we upload on FTP }
end;


end.
