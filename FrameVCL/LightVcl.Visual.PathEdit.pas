UNIT LightVcl.Visual.PathEdit;

{=============================================================================================================
   www.GabrielMoraru.com
   2026.12.25
--------------------------------------------------------------------------------------------------------------

  TlightPathEdit - An edit box that allows user to choose/enter a file or folder path.

  Features:
     OnPressEnter  - Event is triggered when the user pressed Enter
     OnApply       - Event is triggered when the user pressed Apply btn
     InputType     - Type of input that the control accepts: File and Folder
     Path          - Path as entered by user
     FileListBox   - Can automatically update the linked FileListBox to navigate to the specified folder

     Backspace     - Lets user go one folder up by pressing a shortcut
     CheckCanWrite - If true, the control will verify if it has write access to the folder selected by the user.

  Network paths (\\server\share, and a drive letter that stands for a share):
     Windows can need 11 seconds and more to answer for a server that is off.
     So the box asks in a worker thread, a short pause after the last change. Until the answer comes the box has the neutral color and the Apply button is disabled.
     PathIsValid, PathIsValidMsg and PathHasValidChars still ask at once and wait for the answer.


  Tester:
     c:\Projects\Testers\Cubic VCL LightVcl.Visual.PathEdit\LightVcl.Visual.PathEdit_Tester.dpr

  See: What's the difference between CreateWnd and CreateWindowHandle?
       https://stackoverflow.com/questions/582903/whats-the-difference-between-createwnd-and-createwindowhandle
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
  Winapi.Windows,
  System.SysUtils, System.Classes, System.IOUtils,
  Vcl.StdCtrls, Vcl.Controls, Vcl.Graphics, Vcl.ImgList, Vcl.CONSTs, Vcl.FileCtrl, Vcl.ExtCtrls,
  LightCore, LightVcl.Common.Dialogs;

TYPE
  TNetworkAnswer = (naWaiting, naValid, naInvalid, naAway);  { What the worker thread found about a network path. naAway = the share itself is not there, so no folder can be created on it }

  TValidity= (vaNone, vaValid, vaInvalid);                   { Normal / Green / Red color }
  TInputType= (itFile, itFolder);                            { What kind of path will the user type in this control: folder or file }

  TlightPathEdit = class(TCustomGroupBox)
   private
     Initialized     : Boolean;
     btnApply        : TButton;
     btnCreate       : TButton;
     btnExplore      : TButton;
     edtPath         : TButtonedEdit;
     FDirListBox     : TDirectoryListBox;
     imgList         : TImageList;
     FFileList       : TFileListBox;
     FInputType      : TInputType;
     FFileFilter     : string;
     FOpenDlgTitle   : string;
     FOpenSrc        : Boolean;
     FShowApply      : Boolean;
     FShowCreate     : Boolean;
     FCheckCanWrite  : Boolean;
     FOnApply        : TNotifyEvent;
     FOnCreateFolder : TNotifyEvent;
     FOnPathChanged  : TNotifyEvent;
     FOnPressEnter   : TNotifyEvent;
     FStyleOff       : TStyleElements;                       { For ShowEditColor }
     FNetTimer       : TTimer;                               { NIL until the first network path. First waits for a pause in the typing, then looks for the answer }
     FNetAnswer      : TFunc<TNetworkAnswer>;                { Reads the answer of the running question. NIL = no question runs. An old question keeps its own answer, so nobody reads it }
     FNetPathChanged : Boolean;                              { The path was changed: the answer must also update the buttons and the linked list boxes }
     function  newButton(CONST aName, aCaption, aHint: string; aWidth, aTabOrder: Integer; aOnClick: TNotifyEvent): TButton;
     function  textHasValidChars: string;
     procedure askNetworkLater;
     procedure cancelNetwork;
     procedure netTimerTick  (Sender: TObject);
     procedure showNetworkAnswer(Answer: TNetworkAnswer);
     procedure showValidity(IsValid: Boolean);               { Green or red }
     procedure syncDirectory;
     procedure syncFileList(IsValid: Boolean);
     procedure btnCreateClick  (Sender: TObject);
     procedure btnBrowseClick  (Sender: TObject);
     procedure btnExploreClick (Sender: TObject);
     procedure btnApplyClick   (Sender: TObject);
     procedure edtPathChange   (Sender: TObject);  //override;
     procedure edtKeyPress     (Sender: TObject; var Key: Char);
     procedure edtPathOnClick (Sender: TObject);
     procedure edtKeyDown    (Sender: TObject; var Key: Word; Shift: TShiftState);
     procedure setFileList   (const Value: TFileListBox);
     procedure setDirListBox (const Value: TDirectoryListBox);
     class function canWriteToFolder(const Folder: string): Boolean; static;
     procedure setPath         (const Value: string);
     procedure setInputType    (const Value: TInputType);
     procedure setOpenSrc      (const Value: Boolean);
     procedure setShowCreate   (const Value: Boolean);
     procedure setReadOnly     (const Value: Boolean);
     function  getPath: string;
     function  isFilterStored: Boolean;
     function  getReadOnly: Boolean;
     procedure inputTypeChanged;
     procedure loadIcons(Side: Integer);
     procedure setShowApply(const Value: Boolean);
   protected
     procedure PathChanged;
     procedure CheckPathValidity;           { Makes the control green when the path exists and red when it doesn't exist }
     procedure Click; override;
     procedure CreateWnd; override;
     procedure ChangeScale(M, D: Integer; isDpiChange: Boolean); override;
     procedure SetEnabled(Value: Boolean); override;
     procedure Notification(AComponent: TComponent; Operation: TOperation); override;
     procedure NavigateUp;
   public
     constructor Create(aOwner: TComponent);  override;
     procedure GrowToFont;                  { Makes the control higher when its font is too large for it. Never makes it smaller }
     function  PathHasValidChars: string;   { Returns '' when the input string (path) is valid and and error msg when it is not valid }
     function  PathIsValid: string;         { Returns '' when the input string (path) is valid and and error msg when it is not valid }
     function  PathIsValidMsg: boolean;     { Returns true when the input string (path) is valid and and error msg when it is not valid }

     function  GetFiles(CONST FileType: string; CONST ReturnFullPath, DigSubdirectories: Boolean; ExcludeFolders: TStrings= nil): TStringList;
   published
     property FileListBox   : TFileListBox read FFileList     write setFileList;
     property Directory     : TDirectoryListBox  read FDirListBox   write setDirListBox;
     property Path          : string       read getPath       write setPath;
     property FileFilter    : string       read FFileFilter   write FFileFilter     stored IsFilterStored;      { Has meaninng ONLY when InputType is 'itFile' }
     property OpenDlgTitle  : string       read FOpenDlgTitle write FOpenDlgTitle;
     property IsReadOnly    : Boolean      read getReadOnly   write setReadOnly     default FALSE;
     property InputType     : TInputType   read FInputType    write setInputType    default itFolder;

     property ShowCreateBtn : Boolean      read FShowCreate   write setShowCreate   default TRUE;
     property ShowOpenSrc   : Boolean      read FOpenSrc      write setOpenSrc      default TRUE;
     property ShowApplyBtn  : Boolean      read FShowApply    write setShowApply    default FALSE;
     property CheckCanWrite : Boolean      read FCheckCanWrite write FCheckCanWrite   default FALSE;

     {EVENTS}
     property OnPressEnter  : TNotifyEvent read FOnPressEnter   write FOnPressEnter;
     property OnPathChanged : TNotifyEvent read FOnPathChanged  write FOnPathChanged;
     property OnCreateFolder: TNotifyEvent read FOnCreateFolder write FOnCreateFolder;
     property OnApplyButton : TNotifyEvent read FOnApply        write FOnApply;

     property Align;
     property Anchors;
     property BiDiMode;
     property Caption;
     property Color;
     property Constraints;
     property Ctl3D;
     property DockSite;
     property DoubleBuffered;
     property DragCursor;
     property DragKind;
     property DragMode;
     property Enabled;
     property Font;
     property Padding;
     property ParentBackground default True;
     property ParentBiDiMode;
     property ParentColor;
     property ParentCtl3D;
     property ParentDoubleBuffered;
     property ParentFont;
     property ParentShowHint;
     property PopupMenu;
     property ShowHint;
     property TabOrder;
     property TabStop;
     property Touch;
     property Visible;
     property StyleElements;
     property OnAlignInsertBefore;
     property OnAlignPosition;
     property OnClick;
     property OnContextPopup;
     property OnDblClick;
     property OnDragDrop;
     property OnDockDrop;
     property OnDockOver;
     property OnDragOver;
     property OnEndDock;
     property OnEndDrag;
     property OnEnter;
     property OnExit;
     property OnGesture;
     property OnGetSiteInfo;
     property OnMouseActivate;
     property OnMouseDown;
     property OnMouseEnter;
     property OnMouseLeave;
     property OnMouseMove;
     property OnMouseUp;
     property OnStartDock;
     property OnStartDrag;
     property OnUnDock;
  end;


procedure Register;

IMPLEMENTATION {$R LightVcl.Visual.PathEdit.res}

USES
   Winapi.Messages, System.Math,
   LightCore.Colors, LightVcl.Visual.Edit, LightVcl.Common.ExecuteShell, LightCore.IO, LightCore.TextFile, LightVcl.Common.IO, LightCore.Win.IO;

CONST
   IconSize = 16;                 { Of the folder icon, at 100 % Windows scale }
   BtnPadding = 16;               { Of a button: the border and the space around its text, left and right together, at 100 % Windows scale }
   NetTypingPause = 500;          { ms without a change before a network path is checked }
   NetLookPause   = 100;          { ms between two looks for the answer }


TYPE
  { A button that is always wide enough for its text: a translation can be longer than the English word }
  TPathButton = class(TButton)
   private
     FMinWidth: Integer;          { At 100 % Windows scale }
     procedure fitToText;
     procedure CMTextChanged(var Msg: TMessage); message CM_TEXTCHANGED;
     procedure CMFontChanged(var Msg: TMessage); message CM_FONTCHANGED;
   protected
     procedure ChangeScale(M, D: Integer; isDpiChange: Boolean); override;
  end;


procedure TPathButton.fitToText;
VAR Bmp: TBitmap;
begin
 if FMinWidth = 0 then EXIT;      { Still under construction }

 Bmp:= TBitmap.Create;            { Works also before the button has a window }
 TRY
   Bmp.Canvas.Font:= Font;
   Width:= Max(ScaleValue(FMinWidth), Bmp.Canvas.TextWidth(Caption)+ ScaleValue(BtnPadding));
 FINALLY
   FreeAndNil(Bmp);
 END;
end;


procedure TPathButton.CMTextChanged(var Msg: TMessage);
begin
 inherited;
 fitToText;
end;


procedure TPathButton.CMFontChanged(var Msg: TMessage);
begin
 inherited;
 fitToText;
end;


procedure TPathButton.ChangeScale(M, D: Integer; isDpiChange: Boolean);
begin
 inherited ChangeScale(M, D, isDpiChange);
 if NOT isDpiChange
 then FMinWidth:= MulDiv(FMinWidth, M, D);     { ScaleBy: the PPI, which ScaleValue uses, stays the same }
 fitToText;
end;





constructor TlightPathEdit.Create(aOwner: TComponent);
begin
 inherited Create(aOwner); // Note: Don't set 'Parent:= Owner' in constructor. Details: http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create
 Height     := 49;            // Below 49 the edit box cuts the lower part of the text in Segoe UI 10 (the default font of the application is Segoe UI 9)
 Width      := 350;
 FileListBox:= NIL;
 FInputType := itFolder;
 FShowCreate:= TRUE;
 FOpenSrc   := TRUE;
 FShowApply := FALSE;                          // Invisible until Changed is triggered. The it is put to visible ONLY if the user set so in ObjectInspector

 ImgList:= TImageList.Create(Self);   { Freed by Self }
 loadIcons(IconSize);

 edtPath:= TButtonedEdit.Create(Self);
 edtPath.Name                := 'PathEdit';
 edtPath.Text                := '';              // This must be AFTER edtPath.Name because setting edtPath.Name will also set the edtPath.Text
 edtPath.Parent              := Self;            // Here I can set the parent
 edtPath.Images              := imgList;
 edtPath.OnRightButtonClick  := btnBrowseClick;
 edtPath.OnKeyPress          := edtKeyPress;
 edtPath.OnClick             := edtPathOnClick; // Recompute validity color on click
 edtPath.OnChange            := edtPathChange;
 edtPath.OnKeyDown           := edtKeyDown;
 edtPath.RightButton.ImageIndex:= 0;
 edtPath.RightButton.HotImageIndex:= 1;
 edtPath.RightButton.Visible := TRUE;
 { Layout here, not in CreateWnd: VCL scales a form and all its children (margins too, TControl.ScaleMargins) to the monitor's PPI before any window exists.
   Margins written in CreateWnd would land after that scaling and stay at their 96 PPI values. }
 edtPath.TabOrder            := 0;
 edtPath.ParentFont          := TRUE;
 edtPath.Align               := alClient;
 edtPath.Margins.SetBounds(3, 2, 1, 1);
 edtPath.AlignWithMargins    := TRUE;

 btnApply  := newButton('ButtonApply'  , 'Apply' , 'Apply changes'                              , 48, 1, btnApplyClick);   { The user will write code for its event handler }
 btnExplore:= newButton('ButtonExplore', '^'     , 'Locate this file/folder in Windows Explorer', 28, 2, btnExploreClick);
 btnCreate := newButton('ButtonCreate' , 'Create', 'Create folder'                              , 56, 3, btnCreateClick);  // Width: 48 cut the caption 'Create' in the default font of the application (Segoe UI)
 // Note: FreeNotification(Self) only needed if control is parented to something other than Self

 btnApply.Visible := FALSE;                  // Invisible until Changed is triggered. Then it is put to visible ONLY if the user set ShowApplyBtn in Object Inspector
 btnApply.Enabled := FALSE;                  // Not enabled until Changed is triggered (the user changes the path)
 btnCreate.Visible:= FShowCreate;
 btnCreate.Enabled:= FALSE;                  // Not enabled until Changed is triggered
end;


{ One of the buttons at the right side of the edit box. aWidth = the smallest width: the button grows with its text }
function TlightPathEdit.newButton(CONST aName, aCaption, aHint: string; aWidth, aTabOrder: Integer; aOnClick: TNotifyEvent): TButton;
begin
 Result:= TPathButton.Create(Self);
 Result.Name            := aName;
 Result.Parent          := Self;
 TPathButton(Result).FMinWidth:= aWidth;
 Result.Margins.SetBounds(1, 1, 1, 1);
 Result.AlignWithMargins:= TRUE;
 Result.Align           := alRight;
 Result.Hint            := aHint;
 Result.Caption         := aCaption;      // After Name: setting Name also sets the Caption
 Result.TabOrder        := aTabOrder;
 Result.OnClick         := aOnClick;
end;


{ Fills imgList with the two folder icons, Side x Side pixels. AddIcon stretches the icon of the resource to the size of the list }
procedure TlightPathEdit.loadIcons(Side: Integer);
VAR myicon: TIcon;
begin
 imgList.SetSize(Side, Side);         { Empties the list }
 myicon := TIcon.Create;
 TRY
   myicon.LoadFromResourceName(HInstance, 'xFOLDER');         { IMPORTANT: This must start with X. Reason: Icon resources are sorted alphabetically when linked, and the Windows shell uses the first icon for executables. Since VCL assumes 'MAINICON', all other icons must have names that appear after 'MAINICON' in alphabetical order. }
   ImgList.AddIcon(myicon);
   myicon.LoadFromResourceName(HInstance, 'xFOLDER_OPEN');
   ImgList.AddIcon(myicon);
 FINALLY
   FreeAndNil(myicon);
 end;
end;


{ VCL scales the controls to the PPI of the monitor, but an image list keeps its size }
procedure TlightPathEdit.ChangeScale(M, D: Integer; isDpiChange: Boolean);
begin
 inherited ChangeScale(M, D, isDpiChange);

 if isDpiChange AND (imgList.Width <> ScaleValue(IconSize)) then
  begin
   edtPath.Images:= NIL;
   loadIcons(ScaleValue(IconSize));
   edtPath.Images:= imgList;          { Assigned after the icons exist: SetImages sizes the button to the list }
  end;
end;


{ Two lines of text (the caption of the group box and the path) plus 15 pixels for the borders and margins }
procedure TlightPathEdit.GrowToFont;
VAR
   Bmp: TBitmap;
   Needed: Integer;
begin
 Bmp:= TBitmap.Create;
 TRY
   Bmp.Canvas.Font:= Font;
   Needed:= 2* Bmp.Canvas.TextHeight('Wg')+ ScaleValue(15);
 FINALLY
   FreeAndNil(Bmp);
 END;
 if Height < Needed
 then Height:= Needed;
end;


{ CreateWnd is called AFTER TIniFileVCL.LoadForm
  CreateWnd can be called more than once:
  http://docs.embarcadero.com/products/rad_studio/delphiAndcpp2009/HelpUpdate2/EN/html/delphivclwin32/Controls_TWinControl_CreateWnd.html }
procedure TlightPathEdit.CreateWnd;
begin
 inherited CreateWnd;

 if NOT Initialized then      { Make sure we don't call this code twice }
  begin
   Initialized             := TRUE;
   InputTypeChanged;          { We set the green/red color }
  end;
end;




{-----------------------------------------------------------------------------------------------------------------------
   USER INPUT
-----------------------------------------------------------------------------------------------------------------------}

{ Event handler for edtPath.OnChange.
  Note: Delphi bug - TEdit.OnChange triggers when Ctrl+A is pressed.
  See: http://stackoverflow.com/questions/42230077 }
procedure TlightPathEdit.edtPathChange(Sender: TObject);
begin
 PathChanged;
end;


{ Called when the path changes. Updates button states, linked controls, and triggers events. }
procedure TlightPathEdit.PathChanged;
begin
 cancelNetwork;
 btnApply.Visible:= ShowApplyBtn;

 if PathIsOnNetwork(edtPath.Text) then
  begin
   if NOT (csLoading in ComponentState)
   then ShowEditColor(edtPath, clWindow, FStyleOff);
   btnCreate.Enabled:= FALSE;       { Enter in the box presses Create, which would wait for the server on the main thread }
   btnApply .Enabled:= FALSE;
   FNetPathChanged:= TRUE;
   askNetworkLater;                 { Its answer does the rest: showNetworkAnswer }

   if Assigned(FOnPathChanged)
   then FOnPathChanged(Self);
   EXIT;
  end;

 CheckPathValidity;

 btnCreate.Enabled:= PathHasValidChars = '';
 btnApply .Enabled:= PathIsValid = '';

 { Sync the linked TDirectoryListBox if the path is valid }
 if DirectoryExists(Path)
 then syncDirectory;

 { Trigger the OnPathChanged event }
 if Assigned(FOnPathChanged)
 then FOnPathChanged(Self);

 { Sync the linked TFileListBox }
 if (FFileList <> NIL) AND (InputType = itFolder)
 then syncFileList(PathIsValid = '');
end;


procedure TlightPathEdit.syncDirectory;
VAR
   OldEvent: TNotifyEvent;
begin
 if Assigned(Directory) then
  begin
   OldEvent:= Directory.OnChange;    // Temporarily disable event to prevent recursion
   Directory.OnChange:= NIL;
   TRY
     Directory.Directory:= Path;     // Raises EInOutError for a folder that exists but cannot be opened (access denied)
   FINALLY
     Directory.OnChange:= OldEvent;
   END;
  end;
end;


procedure TlightPathEdit.syncFileList(IsValid: Boolean);
begin
 if (FFileList <> NIL) AND (InputType = itFolder) then
   if IsValid
   then FFileList.Directory:= Path
   else FFileList.Directory:= GetMyDocuments;
end;


{ Event handler for edtPath.OnKeyPress.
  Handles Enter key to trigger folder creation or OnPressEnter event. }
procedure TlightPathEdit.edtKeyPress(Sender: TObject; var Key: Char);
begin
 if (Ord(Key) = VK_RETURN) then
  begin
   if btnCreate.Visible AND btnCreate.Enabled
   then btnCreateClick(Self);

   if Assigned(FOnPressEnter)
   then FOnPressEnter(Self);
 end;
end;


procedure TlightPathEdit.btnBrowseClick(Sender: TObject);
VAR s: string;
begin
 s:= Path;

 case InputType of
  itFile:
     begin
       if PromptToLoadFile(s, FFileFilter, FOpenDlgTitle)
       then Path:= s;
     end;

  itFolder:
     begin
       if SelectAFolder(s, FOpenDlgTitle)
       then Path:= s;
     end;
 end;
end;


procedure TlightPathEdit.InputTypeChanged;
begin
 CheckPathValidity;      { Check validity AFTER the folder was created }

 if InputType = itfolder
 then edtPath.RightButton.Hint:= 'Browse for a folder'
 else edtPath.RightButton.Hint:= 'Browse for a file';

 if InputType = itfolder
 then btnExplore.Hint:= 'Locate this folder in Windows Explorer'
 else btnExplore.Hint:= 'Locate this file in Windows Explorer';

 { Set caption ONLY if the user has not set something else }
 if (Caption = 'Folder') OR (Caption = 'File') then
   if InputType = itfolder
   then Caption:= 'Folder'
   else Caption:= 'File';
end;


procedure TlightPathEdit.setInputType(const Value: TInputType);
begin
 FInputType := Value;
 InputTypeChanged;
end;



function TlightPathEdit.IsFilterStored: Boolean;
begin
  Result:= SDefaultFilter <> FFileFilter;
end;



{-----------------------------------------------------------------------------------------------------------------------
   CHECK VALIDITY
-----------------------------------------------------------------------------------------------------------------------}

{ Checks Path in a worker thread. The result reads the answer, at any time.
  Not a method: the control can be freed while Windows still waits for the server, so the thread must not know the control. }
function askInThread(CONST Path: string; InputType: TInputType; NeedWrite: Boolean): TFunc<TNetworkAnswer>;
VAR Answer: TNetworkAnswer;
begin
 Answer:= naWaiting;
 TThread.CreateAnonymousThread(
   procedure
   VAR IsValid: Boolean;
   begin
     if InputType = itFile
     then IsValid:= FileExists(Path)
     else IsValid:= DirectoryExists(Path) AND (NOT NeedWrite OR TlightPathEdit.canWriteToFolder(Path));

     if IsValid
     then Answer:= naValid
     else
       if DirectoryExists(Trail(ExtractFileDrive(Path)))
       then Answer:= naInvalid
       else Answer:= naAway;
   end).Start;

 Result:=
   function: TNetworkAnswer
   begin
     Result:= Answer;
   end;
end;


{ Forgets the running question. Its thread ends by itself }
procedure TlightPathEdit.cancelNetwork;
begin
 FNetAnswer     := NIL;
 FNetPathChanged:= FALSE;
 if FNetTimer <> NIL
 then FNetTimer.Enabled:= FALSE;
end;


procedure TlightPathEdit.askNetworkLater;
begin
 if FNetTimer = NIL then
  begin
   FNetTimer:= TTimer.Create(Self);        { Freed by Self }
   FNetTimer.OnTimer:= netTimerTick;
  end;

 FNetAnswer:= NIL;
 FNetTimer.Enabled := FALSE;               { Restarts the pause }
 FNetTimer.Interval:= NetTypingPause;
 FNetTimer.Enabled := TRUE;
end;


procedure TlightPathEdit.netTimerTick(Sender: TObject);
VAR Answer: TNetworkAnswer;
begin
 { The pause is over: ask }
 if NOT Assigned(FNetAnswer) then
  begin
   FNetAnswer:= askInThread(Path, InputType, FCheckCanWrite);
   FNetTimer.Interval:= NetLookPause;
   EXIT;
  end;

 Answer:= FNetAnswer();
 if Answer <> naWaiting
 then showNetworkAnswer(Answer);
end;


procedure TlightPathEdit.showNetworkAnswer(Answer: TNetworkAnswer);
VAR IsValid, AfterChange: Boolean;
begin
 IsValid    := Answer = naValid;
 AfterChange:= FNetPathChanged;
 cancelNetwork;                            { First: a linked list box can raise below }

 showValidity(IsValid);

 { Only after a change of the path, as for a local path. A click in the box asks only for the color: it must not enable Apply again }
 if AfterChange then
  begin
   btnCreate.Enabled:= (Answer <> naAway) AND Enabled AND (textHasValidChars = '');
   btnApply .Enabled:= IsValid AND Enabled AND (textHasValidChars = '');

   if IsValid AND (InputType = itFolder)
   then syncDirectory;
   syncFileList(IsValid);
  end;
end;


procedure TlightPathEdit.CheckPathValidity; { Makes the control green when the path exists and red when it doesn't exist }
begin
 if csLoading in ComponentState then EXIT;

 if PathIsOnNetwork(edtPath.Text) then
  begin
   askNetworkLater;          { The color stays until the answer comes }
   EXIT;
  end;

 { Empty path - neutral color instead of red }
 if edtPath.Text = '' then
  begin
   ShowEditColor(edtPath, clWindow, FStyleOff);
   EXIT;
  end;

 case InputType of
  itFile  : showValidity(FileExists(Path));
  itFolder: showValidity(DirectoryExists(Path) AND (NOT FCheckCanWrite OR canWriteToFolder(Path)));
 end;
end;


procedure TlightPathEdit.showValidity(IsValid: Boolean);
begin
 if IsValid
 then ShowEditColor(edtPath, clGreenWashed, FStyleOff)
 else ShowEditColor(edtPath, clRedFade, FStyleOff);
end;



{ Works in both modes (itFile/itFolder).
  Does NOT check if the file/folder exists. }
function TlightPathEdit.PathHasValidChars: string;
begin
 Result:= textHasValidChars;

 { Disk in drive }
 if (Result = '')
 AND (InputType= itFolder)
 AND NOT DiskInDrive(System.IOUtils.TDirectory.GetDirectoryRoot(edtPath.Text))
 then Result:= 'Lock on folder failed. Disk not in drive!';
end;


{ The part of PathHasValidChars that reads only the text, never the disk }
function TlightPathEdit.textHasValidChars: string;
begin
 Result:= '';

 if Trim(edtPath.Text) = ''            { Only spaces: TDirectory.GetDirectoryRoot, called by PathHasValidChars, raises for such a path }
 then EXIT('The path is empty!');

 if Length(Trail(edtPath.Text)) > MAXPATH
 then EXIT('Path is too long: '+ CRLFw+ edtPath.Text);

 { Valid colon }
 if NOT LightCore.IO.PathHasValidColon(edtPath.Text)
 then EXIT('The path has invalid characters!');

// HasValidFileNameChars only work with file names, not also with full paths
 { Valid chars }
 if (InputType= itFile)
 AND NOT System.IOUtils.TPath.HasValidFileNameChars(extractfilename(edtPath.Text), FALSE)
 then EXIT('The path has invalid characters!');

 if (InputType= itFolder) then
  begin
   if NOT PathNameIsValid(edtPath.Text)
   then EXIT('Invalid characters in path!');
  end;
end;



function TlightPathEdit.PathIsValid: string;    { Returns '' when the path is valid AND exists }
begin
 Result:= PathHasValidChars;

 { File exists? }
 if (Result = '')
 AND (InputType= itFile)
 AND NOT FileExists(edtPath.Text)
 then EXIT('File does not exist: '+ edtPath.Text);

 { Dir exists? }
 if (Result = '')
 AND (InputType= itFolder)
 AND NOT DirectoryExists(edtPath.Text)
 then EXIT('Folder does not exist: '+ edtPath.Text);

 { Write access? }
 if (Result = '')
 AND FCheckCanWrite
 AND (InputType= itFolder)
 AND NOT CanWriteToFolder(edtPath.Text)
 then EXIT('Cannot write to folder: '+ edtPath.Text);
end;



function TlightPathEdit.PathIsValidMsg: boolean;
VAR s: string;
begin
 s:= PathIsValid;
 Result:= s= '';
 if NOT Result
 then MessageError(s);
end;



procedure TlightPathEdit.Click;
begin
  inherited Click;
  CheckPathValidity;   // Recompute color on click - useful when path validity has changed externally
end;


{ Event handler for edtPath.OnClick.
  Recomputes color (red/green) on mouse click. Useful when path validity has changed externally. }
procedure TlightPathEdit.edtPathOnClick(Sender: TObject);
begin
  CheckPathValidity;
end;



procedure TlightPathEdit.setReadOnly(const Value: Boolean);
begin
  edtPath.ReadOnly:= Value
end;

function TlightPathEdit.getReadOnly: Boolean;
begin
 Result:= edtPath.ReadOnly;
end;

procedure TlightPathEdit.SetEnabled(Value: Boolean);
begin
  inherited;
  edtPath.Enabled:= Value;
  btnExplore.Enabled:= Value;
  if Value
  then PathChanged  { Recompute validity-dependent button states }
  else
    begin
      btnCreate.Enabled:= FALSE;
      btnApply.Enabled:= FALSE;
    end;
end;


function TlightPathEdit.getPath: string;
begin
 Result:= edtPath.Text;

 if (InputType= itFolder)
 AND (Result <> '')
 then Result:= Trail(Trim(edtPath.Text));
end;


procedure TlightPathEdit.setPath(const Value: string);
begin
 if csLoading in ComponentState
 then
  begin
   edtPath.OnChange := NIL;
   edtPath.Text:= Value;
   edtPath.OnChange := edtPathChange;
  end
 else
   if InputType= itFolder
   then edtPath.Text:= Trail(Value)
   else edtPath.Text:= Value;
end;



procedure TlightPathEdit.btnCreateClick(Sender: TObject);  { Creates the folder }
VAR s: string;
begin
 s:= PathHasValidChars;

 if s > '' then
  begin
   MessageError(s);
   EXIT;
  end;

 if (InputType= itFolder)
 then ForceDirectoriesMsg(Path)
 else
   if NOT FileExists(Path)     { StringToFile opens an existing file for writing, which raises for a read-only file, a file in use or one in Program Files }
   then StringToFile(Path, '', woAppend);

 PathChanged;

 if Assigned(FOnCreateFolder )
 then FOnCreateFolder(Self);         { event }
end;



{-----------------------------------------------------------------------------------------------------------------------
   BUTTONS
-----------------------------------------------------------------------------------------------------------------------}

procedure TlightPathEdit.setShowCreate(const Value: Boolean);
begin
 FShowCreate := Value;
 btnCreate.Visible:= FShowCreate;
end;


procedure TlightPathEdit.setOpenSrc(const Value: Boolean);
begin
 FOpenSrc := Value;
 btnExplore.Visible:= FOpenSrc;
end;


procedure TlightPathEdit.setShowApply(const Value: Boolean);
begin
 FShowApply := Value;
 btnApply.Visible:= FShowApply;
end;


procedure TlightPathEdit.btnApplyClick(Sender: TObject);
begin
 btnApply.Enabled:= FALSE;  { Don't let the user press Apply multiple times }
 if Assigned(FOnApply)
 then FOnApply(Sender);
end;


procedure TlightPathEdit.btnExploreClick(Sender: TObject);
begin
 if Path = ''
 then MessageError('No file/folder selected!')
 else
   case InputType of
    itFile:
       if FileExists(Path)
       then ExecuteExplorerSelect(Path)
       else MessageError('File does not exist: '+ Path);
    itFolder: ExecuteExplorer(Path);
   end;
end;




{-----------------------------------------------------------------------------------------------------------------------
   NOTIFICATION / FREE NOTIFICATION
-----------------------------------------------------------------------------------------------------------------------}

procedure TlightPathEdit.Notification(AComponent: TComponent; Operation: TOperation);
begin
 inherited;
 if Operation = opRemove then
  begin
   if AComponent = FFileList
   then FFileList:= NIL;
   if AComponent = FDirListBox
   then FDirListBox:= NIL;
  end;
end;


procedure TlightPathEdit.setFileList(const Value: TFileListBox);
begin
 if FFileList <> Value then
  begin
   if Assigned(FFileList)
   then FFileList.RemoveFreeNotification(Self);
   FFileList:= Value;
   if Assigned(FFileList)
   then FFileList.FreeNotification(Self);
  end;
end;


procedure TlightPathEdit.setDirListBox(const Value: TDirectoryListBox);
begin
 if FDirListBox <> Value then
  begin
   if Assigned(FDirListBox)
   then FDirListBox.RemoveFreeNotification(Self);
   FDirListBox:= Value;
   if Assigned(FDirListBox)
   then FDirListBox.FreeNotification(Self);
  end;
end;



{-----------------------------------------------------------------------------------------------------------------------
   NAVIGATE UP (Alt+Up - standard Windows Explorer shortcut)
-----------------------------------------------------------------------------------------------------------------------}

procedure TlightPathEdit.edtKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
 if (Key = VK_UP) AND (Shift = [ssAlt]) AND (InputType = itFolder) then
  begin
   NavigateUp;
   Key:= 0;
  end;
end;


procedure TlightPathEdit.NavigateUp;
VAR
  CurrentDir, ParentDir: string;
begin
 if (InputType <> itFolder) OR (edtPath.Text = '') then EXIT;

 CurrentDir:= ExcludeTrailingPathDelimiter(edtPath.Text);
 ParentDir:= ExtractFileDir(CurrentDir);

 if (ParentDir <> '') AND (ParentDir <> CurrentDir)
 then Path:= ParentDir;
end;



{-----------------------------------------------------------------------------------------------------------------------
   WRITE ACCESS CHECK
-----------------------------------------------------------------------------------------------------------------------}

{ Checks write access by creating a temporary file with FILE_FLAG_DELETE_ON_CLOSE.
  No exception swallowing, no leftover temp files. }
class function TlightPathEdit.canWriteToFolder(const Folder: string): Boolean;
VAR
  TempFile: string;
  H: THandle;
begin
 TempFile:= Trail(Folder) + '~pathEdit_writetest.tmp';
 H:= CreateFile(PChar(TempFile), GENERIC_WRITE, 0, NIL, CREATE_NEW, FILE_ATTRIBUTE_TEMPORARY or FILE_FLAG_DELETE_ON_CLOSE, 0);
 Result:= H <> INVALID_HANDLE_VALUE;
 if Result
 then CloseHandle(H);
end;


function TlightPathEdit.GetFiles(const FileType: string; const ReturnFullPath, DigSubdirectories: Boolean; ExcludeFolders: TStrings): TStringList;
begin
 Result:= ListFilesOf(Path, FileType, ReturnFullPath, DigSubdirectories, ExcludeFolders);
end;





procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TlightPathEdit]);
end;


end.
