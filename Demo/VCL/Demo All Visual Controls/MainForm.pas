UNIT MainForm;

INTERFACE

USES
  System.SysUtils, System.Classes, Vcl.Graphics, Vcl.StdCtrls, Vcl.ComCtrls, Vcl.ExtCtrls, Vcl.WinXCtrls, Vcl.FileCtrl, Vcl.ValEdit, Vcl.Grids, Vcl.Controls, Vcl.Forms, Vcl.Dialogs, Vcl.Mask, Vcl.Samples.Spin, Vcl.CheckLst, Vcl.Themes, Vcl.Styles,
  LightVcl.Visual.ListBox, LightVcl.Visual.StringGridBase, LightVcl.Visual.StringGrid,
  LightVcl.Visual.LabelEdit, LightVcl.Visual.PathEdit, LightVcl.Visual.SpinEditDelayed, LightVcl.Visual.SpinEdit, LightVcl.Visual.FileListBox,
  LightVcl.Visual.FloatSpinEdit, LightVcl.Visual.CheckBox, LightVcl.Visual.MsgDispatcher, LightVcl.Visual.RichEditResize, LightVcl.Visual.GradientPanel,
  LightVcl.Visual.ActivityIndicator, LightVcl.Visual.CreationOrderTester, LightVcl.Visual.CaptionedThumb, LightVcl.Visual.TimeLine, LightVcl.Visual.TrayIcon, LightVcl.Visual.ToolBox, LightVcl.Visual.Timer,
  LightVcl.Visual.StatusBar, LightVcl.Visual.StatusBarSlide, LightCore.NoticeQueue, LightVcl.Visual.Splitter, LightVcl.Visual.ScrollBox, LightVcl.Visual.RichEdit, LightVcl.Visual.RadioButton, LightVcl.Visual.ProxyList, LightVcl.Visual.Panel,
  LightVcl.Visual.MinimalPathLabel, LightVcl.Visual.Memo, LightVcl.Visual.LstEditor, LightVcl.Visual.GroupBox, LightVcl.Visual.GraphChart, LightVcl.Visual.FreeDiskSpace,
  LightVcl.Visual.FileFilter, LightVcl.Visual.Edit, LightVcl.Visual.DirectoryListBox, LightVcl.Visual.CountDown, LightVcl.Visual.ComboBox, LightVcl.Visual.CheckListBox, LightVcl.Visual.AssociateExt, LightVcl.Visual.DropDownSearch,
  LightVcl.Visual.AppData, LightVcl.Visual.AppDataForm;

TYPE
  TfrmMain = class(TLightForm)
    AssociateFileExt1     : TAssociateFileExt;
    BaseStrGrid1          : TBaseStrGrid;
    CationedThumbnail     : TLightCaptionThumbnail;
    CountDown             : TLightCountDown;
    CubicCheckBox1        : TLightCheckBox;
    CheckListBox          : TLightCheckListBox;
    ComboBox              : TLightComboBox;
    CubicDirListBox1      : TLightDirListBox;
    CubicFileList1        : TLightFileList;
    CubicFilterBox1       : TLightFilterBox;
    GroupBox              : TCubicGroupBox;
    ListBox               : TCubicListBox;
    CubicPanel            : TCubicPanel;
    CubicRadioButton1     : TLightRadioButton;
    ScrollBox             : TCubicScrollBox;
    SpinEdit              : TCubicSpinEdit;
    SpinEditD             : TCubicSpinEditD;
    SpinEditSplit         : TCubicSpinEditSplit;
    StatusBar             : TcubicStatusBar;
    CubicTimer            : TCubicTimer;
    CubicTrayIcon         : TCubicTrayIcon;
    ValueListEditor       : TCubicValueListEditor;
    EnhStrGrid1           : TEnhStrGrid;
    FastQChart            : TFastQChart;
    FloatSpinEdit         : TLightFloatSpinEdit;
    FreeDiskSpace1        : TFreeDiskSpace;
    GradPanel1            : TGradPanel;
    MsgDispatcher         : TMsgDispatcher;
    PageControl           : TPageControl;
    ProxyList1            : TProxyList;
    TabSheet1             : TTabSheet;
    tabText               : TTabSheet;
    TabSheet4             : TTabSheet;
    TabSheet5             : TTabSheet;
    TabSheet6             : TTabSheet;
    TabSheet7             : TTabSheet;
    TabSheet8             : TTabSheet;
    TabSheet9             : TTabSheet;
    TimeLine              : TTimeLine;
    ToolBox               : TToolBox;
    CreationOrder_Test    : TCreationOrderTest;
    RichEdit              : TCubicRichEdit;
    Label1                : TLabel;
    Label2                : TLabel;
    Label3                : TLabel;
    pnlRichEditResize     : TPanel;
    RichEditResize1       : TRichEditResize;
    PathEdit              : TlightPathEdit;
    lblMinimalLabel       : TMinimalPathLabel;
    Label4                : TLabel;
    Panel2                : TPanel;
    Memo                  : TLightMemo;
    LabelEdit             : TCubicLabelEdit;
    CubicEdit             : TLightEdit;
    CMinimalLabel         : TMinimalPathLabel;
    Panel1                : TPanel;
    DropDownSearchBox     : TLightDownSearch;
    CubicSplitter         : TCubicSplitter;
    tabStatusBar          : TTabSheet;
    btnNotice             : TButton;
    btnNotices3           : TButton;
    btnNotices20          : TButton;
    btnKinds              : TButton;
    btnLongText           : TButton;
    btnThread             : TButton;
    btnBlocked            : TButton;
    btnProgress           : TButton;
    btnPin                : TButton;
    btnHideProgress       : TButton;
    btnBackground         : TButton;
    btnSkin               : TButton;
    StatusBarSlide        : TStatusBarSlide;
    btnTray               : TButton;
    btnMinimize           : TButton;
    procedure FormShow(Sender: TObject);
    procedure btnNoticeClick(Sender: TObject);
    procedure btnNotices3Click(Sender: TObject);
    procedure btnNotices20Click(Sender: TObject);
    procedure btnKindsClick(Sender: TObject);
    procedure btnLongTextClick(Sender: TObject);
    procedure btnThreadClick(Sender: TObject);
    procedure btnBlockedClick(Sender: TObject);
    procedure btnProgressClick(Sender: TObject);
    procedure btnPinClick(Sender: TObject);
    procedure btnHideProgressClick(Sender: TObject);
    procedure btnBackgroundClick(Sender: TObject);
    procedure btnSkinClick(Sender: TObject);
    procedure DropDownSearchBoxEndSearch(Sender, SelectedItem: TObject);
    procedure btnTrayClick(Sender: TObject);
    procedure CubicTrayIconClick(Sender: TObject);
    procedure btnMinimizeClick(Sender: TObject);
  private
    FPercent: Integer;
    procedure sendNotices(HowMany: Integer);
    procedure backFromTray;
    procedure backFromMinimized;
  public
    destructor Destroy; override;
    procedure CreateSearchBox; // Dynamically created. del
  end;

VAR
  frmMain: TfrmMain;

IMPLEMENTATION  {$R *.dfm}


procedure TfrmMain.FormShow(Sender: TObject);
begin
  DropDownSearchBox.AddDemoStrings;
  {
  VAR RichResize:= TRichEditResize.Create(pnlRichEditResize);
  RichResize.Parent:= pnlRichEditResize;
  RichResize.ParentPanel:= pnlRichEditResize;  }
end;


procedure TfrmMain.DropDownSearchBoxEndSearch(Sender, SelectedItem: TObject);
begin
  Caption:= DropDownSearchBox.SelectedString;
end;



{--------------------------------------------------------------------------------------------------
   TStatusBarSlide
--------------------------------------------------------------------------------------------------}
procedure TfrmMain.btnNoticeClick(Sender: TObject);
begin
  StatusBarSlide.ShowNotice('Project saved at '+ TimeToStr(Now));
end;


procedure TfrmMain.sendNotices(HowMany: Integer);
begin
  for VAR i:= 1 to HowMany do
    StatusBarSlide.ShowNotice('msg'+ IntToStr(i)+ ' of '+ IntToStr(HowMany));
end;


procedure TfrmMain.btnNotices3Click(Sender: TObject);
begin
  sendNotices(3);
end;


procedure TfrmMain.btnNotices20Click(Sender: TObject);
begin
  sendNotices(20);
end;


procedure TfrmMain.btnKindsClick(Sender: TObject);
begin
  StatusBarSlide.ShowNotice('Web site built in 2 s');
  StatusBarSlide.ShowNotice('The picture is larger than 1 MB', nkWarning);
  StatusBarSlide.ShowNotice('The server did not answer', nkError);
end;


procedure TfrmMain.btnLongTextClick(Sender: TObject);
begin
  StatusBarSlide.ShowNotice('3 resources added: Tom & Jerry.jpg, Sunset.jpg, Mountains.png. The files were copied into the resources folder of the project.'#13#10+
                            'The originals stay where they were. You can delete them, or keep them for another project that needs the same pictures.');
end;


procedure TfrmMain.btnThreadClick(Sender: TObject);
begin
  TThread.CreateAnonymousThread(
    procedure
    begin
      StatusBarSlide.ShowNotice('Sent by thread '+ IntToStr(TThread.CurrentThread.ThreadID));
    end).Start;
end;


procedure TfrmMain.btnBlockedClick(Sender: TObject);
begin
  StatusBarSlide.ShowNotice('The program is busy for 5 seconds');
  StatusBarSlide.ShowNotice('The program works again');
  StatusBarSlide.Update;
  Sleep(5000);
end;


procedure TfrmMain.btnProgressClick(Sender: TObject);
begin
  FPercent:= (FPercent+ 5) MOD 105;
  StatusBarSlide.ShowProgress('Uploading '+ IntToStr(FPercent)+ '%');
end;


procedure TfrmMain.btnPinClick(Sender: TObject);
begin
  StatusBarSlide.PinProgressBar;
end;


procedure TfrmMain.btnHideProgressClick(Sender: TObject);
begin
  StatusBarSlide.HideProgress;
end;


procedure TfrmMain.btnBackgroundClick(Sender: TObject);
begin
  StatusBarSlide.SimpleText:= 'Background text of '+ TimeToStr(Now);
end;


procedure TfrmMain.btnSkinClick(Sender: TObject);
CONST
  SkinFile = '\Documents\Embarcadero\Studio\37.0\Styles\Windows10Dark.vsf';     { Delphi 13 installs it }
VAR
  FileName: string;
  Info: TStyleInfo;
begin
  FileName:= GetEnvironmentVariable('PUBLIC')+ SkinFile;
  if FileExists(FileName)
  AND TStyleManager.IsValidStyle(FileName, Info) then      { The name of a style is in the file, and it is not always the name of the file }
    begin
      if TStyleManager.Style[Info.Name] = NIL
      then TStyleManager.LoadFromFile(FileName);
      TStyleManager.TrySetStyle(Info.Name);
    end
  else StatusBarSlide.ShowNotice('The skin cannot be loaded: '+ FileName, nkError);
end;



{--------------------------------------------------------------------------------------------------
   TCubicTrayIcon
--------------------------------------------------------------------------------------------------}
procedure TfrmMain.btnTrayClick(Sender: TObject);
begin
  {$IFDEF AUTOPILOT} CubicTrayIcon.FocusFormOnShow:= FALSE; {$ENDIF}   { Do not take the keyboard from the person at the computer }
  CubicTrayIcon.PutIconInSystray;
  TThread.ForceQueue(NIL, backFromTray, 3000);
end;


procedure TfrmMain.CubicTrayIconClick(Sender: TObject);
begin
  TThread.RemoveQueuedEvents(backFromTray);
  backFromTray;
end;


procedure TfrmMain.backFromTray;
begin
  CubicTrayIcon.PutIconInTaskbar;
end;


procedure TfrmMain.btnMinimizeClick(Sender: TObject);
begin
  AppData.Minimize;
  TThread.ForceQueue(NIL, backFromMinimized, 3000);
end;


procedure TfrmMain.backFromMinimized;
begin
  AppData.Restore;
end;


destructor TfrmMain.Destroy;
begin
  TThread.RemoveQueuedEvents(backFromMinimized);
  TThread.RemoveQueuedEvents(backFromTray);
  inherited Destroy;
end;


//del
procedure TfrmMain.CreateSearchBox; // Dynamically created
VAR
   SearchBox: TLightDownSearch;
begin
  SearchBox:= TLightDownSearch.Create(TabSheet5);
  SearchBox.Parent:= TabSheet5;
  SearchBox.OnEndSearch:= DropDownSearchBoxEndSearch;
  //SearchBox.SetHostParent(Self);
  SearchBox.AddDemoStrings;
end;


end.
