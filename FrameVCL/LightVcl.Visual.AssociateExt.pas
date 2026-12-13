UNIT LightVcl.Visual.AssociateExt;

{=============================================================================================================
   Gabriel Moraru
   2026.01
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------

  A ready-made group box with buttons that associate the application with a file extension (FileType)
  or remove the association, for the current user or for all users.

  http://stackoverflow.com/questions/23316113/control-has-no-parrent-window-error
  http://edn.embarcadero.com/article/20569

=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls,
  LightVcl.Visual.CheckBox, LightVcl.Common.Dialogs;

TYPE
  TAssociateFileExt = class(TGroupBox)
  private
    FFileType: string;
    FAssocName: string;
    FAssociateBtn: TButton;
  public
    btnAssociateDel: TButton;
    chkAllUsers    : TLightCheckBox;
    constructor Create(aOwner: TComponent); override;
    procedure CreateWindowHandle(const Params: TCreateParams); override;

    procedure chkAllUsersClick  (Sender: TObject);
    procedure btnAssociateClick (Sender: TObject);
    procedure btnAssociateDelClick(Sender: TObject);
  published
    property FileType : string read FFileType  write FFileType;                                    { Example:   FileType:= '.txt'  }
    property AssocName: string read FAssocName write FAssocName;                                   { Example:   Winamp Audio File  }
    { The constructor sets DoubleBuffered:= TRUE, which also sets ParentDoubleBuffered to FALSE (TWinControl.SetDoubleBuffered).
      The default must match it, else a ParentDoubleBuffered = TRUE set in the Object Inspector is not written to the DFM }
    property ParentDoubleBuffered default FALSE;
  end;


procedure Register;


IMPLEMENTATION
USES
    LightCore.SystemPermissions, LightCore.Win.Shell;


constructor TAssociateFileExt.Create(aOwner: TComponent);
begin
 inherited Create(aOwner);    // Note: Don't set 'Parent:= Owner' in constructor. Details: stackoverflow.com/questions/6403217

 FFileType:= '.txt';
 FAssocName:= 'Demo Application';

 FAssociateBtn:= TButton.Create(Self);
 FAssociateBtn.SetSubComponent(True);
 FAssociateBtn.Parent:= Self;            // Here I can set the parent

 btnAssociateDel:= TButton.Create(Self);
 btnAssociateDel.Parent:= Self;      // Here I can set the parent

 chkAllUsers:= TLightCheckBox.Create(Self);
 chkAllUsers.Parent:= Self;       // Here I can set the parent

 { The defaults go here, not in CreateWnd: CreateWnd runs after the DFM is read, so it would overwrite the values set in the Object Inspector
   (TWinControl.UpdateShowing creates no window while csReadingState is set). None of these setters needs a window.
   A size set here, before the control has a parent, is scaled to the parent's PPI by TControl.SetParent, together with the child controls. }
   Height:= 129;
   Width := 174;
   Caption:= 'Associate with...';   { A caption needs no window: without one, WM_SETTEXT only stores the text (TWinControl.DefaultHandler passes it to TControl.DefaultHandler) }
   DoubleBuffered:= True;

   FAssociateBtn.Visible:= TRUE;
   FAssociateBtn.SetBounds(17, 26, 142, 25);
   FAssociateBtn.Hint:= 'Associate this application with its files. When you double click a file this program will automatically start and load that file.';
   FAssociateBtn.Caption:= 'Associate';
   FAssociateBtn.DoubleBuffered:= TRUE;
   FAssociateBtn.ParentDoubleBuffered:= FALSE;
   FAssociateBtn.ParentFont:= FALSE;
   FAssociateBtn.TabOrder:= 0;
   FAssociateBtn.OnClick:= btnAssociateClick;

   btnAssociateDel.Visible:= TRUE;
   btnAssociateDel.Left:= 17;
   btnAssociateDel.Top:= 53;
   btnAssociateDel.Width:= 142;
   btnAssociateDel.Height:= 25;
   btnAssociateDel.Hint:= 'Remove association';
   btnAssociateDel.Caption:= 'Remove association';
   btnAssociateDel.DoubleBuffered:= TRUE;
   btnAssociateDel.ParentDoubleBuffered:= FALSE;
   btnAssociateDel.ParentFont:= FALSE;
   btnAssociateDel.TabOrder:= 1;
   btnAssociateDel.OnClick:= btnAssociateDelClick;

   chkAllUsers.Visible:= TRUE;
   chkAllUsers.Left:= 31;
   chkAllUsers.Top:= 97;
   chkAllUsers.Width:= 115;
   chkAllUsers.Height:= 17;
   chkAllUsers.Hint:= 'Please note that if you want to do this for all users then you need administrator/elevated rights.';
   chkAllUsers.Caption:= 'Do this for all users';
   chkAllUsers.DoubleBuffered:= TRUE;
   chkAllUsers.ParentDoubleBuffered:= FALSE;
   chkAllUsers.ParentFont:= FALSE;
   chkAllUsers.TabOrder:= 2;
   chkAllUsers.OnClick:= chkAllUsersClick;
end;

procedure TAssociateFileExt.CreatewindowHandle(const Params: TCreateParams);
begin
 inherited CreatewindowHandle(Params);
end;


procedure TAssociateFileExt.chkAllUsersClick(Sender: TObject);
begin
 FAssociateBtn  .ElevationRequired:= chkAllUsers.Checked;
 btnAssociateDel.ElevationRequired:= chkAllUsers.Checked;
end;


procedure TAssociateFileExt.btnAssociateClick(Sender: TObject);
begin
 if AssocName= ''
 then AssocName:= Application.ExeName;

 if AssociateWith(FileType, AssocName, chkAllUsers.Checked, TRUE)
 then MessageInfo('The program will now automatically start when you double click a '+ FileType+ ' file.')
 else
    if chkAllUsers.Checked AND NOT AppHasAdminRights
    then MessageInfo('On Windows Vista/7 you need to run the program with administrator rights in order to set file association for ALL users in the system!');
end;


procedure TAssociateFileExt.btnAssociateDelClick(Sender: TObject);
begin
 if AssociationReset(FileType, chkAllUsers.Checked)
 then MessageInfo('Association removed.')
 else MessageInfo('Cannot delete file association.');
end;




procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TAssociateFileExt]);
end;


end.
