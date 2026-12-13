UNIT FormMain;

{=============================================================================================================
   2025.05
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Use this as a template when you start a new simple application
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes, System.Actions,
  VCL.Menus, Vcl.AppEvnts, Vcl.StdCtrls, Vcl.ComCtrls, Vcl.Forms, Vcl.Controls, Vcl.ExtCtrls, Vcl.ActnList,
  LightVcl.Common.SystemTime, LightVcl.Common.Clipboard, LightVcl.Visual.AppDataForm;

TYPE
  TfrmMain = class(TLightForm)
    Actions     : TActionList;
    MainMenu    : TMainMenu;
    pgCtrl      : TPageControl;
    pnlRight    : TPanel;
    tabMain     : TTabSheet;
    btnStart    : TButton;
    tabSecondary: TTabSheet;
    chkBox1: TCheckBox;
    RadioButton1: TRadioButton;
    RadioButton2: TRadioButton;
    chkBox2: TCheckBox;
    mmo: TMemo;
    procedure FormClose     (Sender: TObject; var Action: TCloseAction);
    procedure FormCreate    (Sender: TObject);
  protected
  private
  public
    procedure FormPostInitialize; override;
    procedure FormPreRelease; override;
 end;

VAR
   frmMain: TfrmMain;

IMPLEMENTATION {$R *.dfm}

USES
   LightCore.Win.Shell, LightVcl.Common.System, LightVcl.Common.ExecuteShell, LightCore.AppData, LightVcl.Visual.AppData, LightVcl.Common.CenterControl, FormUniversalEula;



{--------------------------------------------------------------------------------------------------
   APP START/CLOSE
--------------------------------------------------------------------------------------------------}
procedure TfrmMain.FormCreate(Sender: TObject);
begin
  // Too early to do initialization here!
  // Initialization code is better done in LateInitialize which takes place AFTER the form was properly constructed!
end;


procedure TfrmMain.FormPostInitialize;
begin
  inherited FormPostInitialize;

  AppData.CompanyName:= 'SciVance Technologies';

  // First run
  if AppData.RunningFirstTime
  then
   begin
    TfrmEULA.ShowAsModal;                      // EULA

    // Preparation of the main form
    MainFormCaption('Welcome...');
    CenterForm(Self);
    pgCtrl.ActivePage:= tabMain;                              // Default page to show

    if NOT AppData.RunningHome then
      begin
        // Desktop shortcuts
        LightCore.Win.Shell.CreateShortcut(AppData.AppName, TRUE);        // OnDesktop
        LightCore.Win.Shell.CreateShortcut(AppData.AppName, FALSE);       // OnStartMenu

        // File association
        AssociateWith('.LightSaber', AppData.AppName, FALSE, TRUE);

        // Welcome page
        if NOT AppData.BetaTesterMode  // The program is in BetaTester mode if a file called "betatester" is found in the "System" folder.
        then LightVcl.Common.ExecuteShell.ExecuteURL(AppData.ProductWelcome);
      end;
   end
  else
    MainFormCaption('');
end;




{--------------------------------------------------------------------------------------------------
   CLOSE
--------------------------------------------------------------------------------------------------}
procedure TfrmMain.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action := caFree;
end;


procedure TfrmMain.FormPreRelease;
begin
  inherited;
end;


end.
