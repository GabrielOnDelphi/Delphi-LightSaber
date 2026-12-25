UNIT FormUpdaterRecEditor;
{-------------------------------------------------------------------------------------------------------------
   Editor for RNews
   2025.10
-------------------------------------------------------------------------------------------------------------}

INTERFACE
{$DENYPACKAGEUNIT ON} {Prevents unit from being placed in a package. https://docwiki.embarcadero.com/RADStudio/Alexandria/en/Packages_(Delphi)#Naming_packages }

USES
  System.SysUtils, System.Classes, Vcl.Forms, LightVcl.Visual.AppDataForm,Vcl.StdCtrls, Vcl.Controls, Vcl.ExtCtrls, Vcl.Samples.Spin;

TYPE
  TfrmRecEditor = class(TLightForm)
    btnClose       : TButton;
    btnCopy        : TButton;
    btnSave        : TButton;
    btnLoad        : TButton;
    chkBetaVer     : TCheckBox;
    chkCriticalUpd : TCheckBox;
    cmbTarget      : TComboBox;
    edtHeadline    : TEdit;
    edtOnlineVer   : TEdit;
    GroupBox1      : TGroupBox;
    Label1         : TLabel;
    Label2         : TLabel;
    Label3         : TLabel;
    lblCounter     : TLabel;
    lblVers        : TLabel;
    Memo           : TMemo;
    pnlTop         : TPanel;
    Panel3         : TPanel;
    Panel4         : TPanel;
    Panel5         : TPanel;
    Panel7         : TPanel;
    Panel8         : TPanel;
    pnlBtm         : TPanel;
    spnCounter     : TSpinEdit;
    spnShowCntr    : TSpinEdit;
    edtComment: TEdit;
    procedure FormDestroy (Sender: TObject);
    procedure btnLoadClick(Sender: TObject);
    procedure btnSaveClick(Sender: TObject);
    procedure btnCopyClick(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
  protected                      { Not private: the unit test reaches them through a descendant class }
    FName: string;
    procedure LoadFromFile(const FileName: string);
  public
    class function GetNewsFileName: string; static;
    class procedure CreateFormModal(ParentForm: TForm= NIL); static;
 end;

IMPLEMENTATION  {$R *.DFM}

USES
   LightCore.AppData, LightVcl.Visual.AppData, LightVcl.Common.Clipboard, ciUpdaterRec, LightVcl.Common.Dialogs;


procedure PopulateUsers(Combo: TComboBox);
begin
 Combo.Items.Clear;
 Combo.Items.Add('All users');
 Combo.Items.Add('Registered users');
 Combo.Items.Add('Trial users');
 Combo.Items.Add('Demo users');
 Combo.ItemIndex:= 0;
end;


class procedure TfrmRecEditor.CreateFormModal(ParentForm: TForm= NIL);
VAR Form: TfrmRecEditor;
begin
  TAppData.RaiseIfStillInitializing;

  AppData.CreateFormHidden(TfrmRecEditor, Form, asPosOnly, ParentForm);      { Freed by ShowModal }
  PopulateUsers(Form.cmbTarget);
  if FileExists(GetNewsFileName)
  then Form.LoadFromFile(GetNewsFileName);     { Silent load — no file-open dialog }

  Form.ShowModal;  { Closed by mrOk/mrCancel }
end;


procedure TfrmRecEditor.FormClose(Sender: TObject; var Action: TCloseAction);
begin
  Action:= caFree;
end;


procedure TfrmRecEditor.FormDestroy(Sender: TObject);
begin
  { SaveForm is called automatically by TLightForm.saveBeforeExit (AutoState=asPosOnly).
    Calling it here again wrote the INI a second time, bypassing the FFormSaved single-call guard. }
end;


procedure TfrmRecEditor.btnCopyClick(Sender: TObject);
begin
  if NOT StringToClipboard(GetNewsFileName)
  then MessageWarning('Could not copy to clipboard.');
end;


class function TfrmRecEditor.GetNewsFileName: string;
begin
  Result:= Appdata.AppFolder+ 'OnlineNews.ini';
end;




procedure TfrmRecEditor.btnSaveClick(Sender: TObject);
VAR News: RNews;
begin
  News.Comment     := edtComment.Text;
  News.AppVersion  := edtOnlineVer.Text;
  News.NewsHeadline:= edtHeadline.Text;
  News.NewsBody    := Memo.Text;
  News.NewsID      := spnCounter.Value;
  News.TargetUser  := TTargetUser(cmbTarget.ItemIndex);
  News.CriticalUpd := chkCriticalUpd.Checked;
  News.ShowCounter := spnShowCntr.Value;
  News.IsBetaVers  := chkBetaVer.Checked;

  if FName = ''
  then FName:= GetNewsFileName;
  News.SaveTo(FName);
  MessageInfo('File saved as '+ FName);
end;


procedure TfrmRecEditor.btnLoadClick(Sender: TObject);
VAR FileName: string;
begin
  FileName:= GetNewsFileName;
  if NOT AppData.PromptToLoadFile(FileName, 'INI file|*.ini') then EXIT;   { The parameter is a dialog FILTER ('Descr|*.ext'), not an extension - '.ini' produced a broken filter }
  LoadFromFile(FileName);
end;


{ Load a news file silently (no file-open dialog). Used by CreateFormModal to pre-populate
  the editor with the existing OnlineNews.ini when one is present. }
procedure TfrmRecEditor.LoadFromFile(const FileName: string);
VAR
  News: RNews;
begin
  if NOT News.LoadFrom(FileName) then
   begin
    MessageError('Cannot load: not a valid LightUpdater news file (signature/version mismatch).');
    EXIT;
   end;

  FName:= FileName;    { Only now: btnSave writes into FName, so it must be the file that the editor shows }

  edtComment.Text     := News.Comment;
  edtOnlineVer.Text   := News.AppVersion;
  edtHeadline.Text    := News.NewsHeadline;
  Memo.Text           := News.NewsBody;               // ToDo: Add support for links
  spnCounter.Value    := News.NewsID;
  spnShowCntr.Value   := News.ShowCounter;
  cmbTarget.ItemIndex := Ord(News.TargetUser);
  chkBetaVer.Checked  := News.IsBetaVers;
  chkCriticalUpd.Checked:= News.CriticalUpd;
end;


end.
