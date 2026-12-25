UNIT LightFmx.Common.IniFile;

{=============================================================================================================
   2026.12.24
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
  Same as LightCore.INIFile but adds support for forms to save themselves to disk.
  INI file name/file path is automatically calculated.
--------------------------------------------------------------------------------------------------------------

  Self saving forms:
     Using SaveForm/LoadForm, a form with lots of controls (like checkboxes/radiobuttons) can save its status
     to disk on shutdown and resume exactly from where it left on application startup.
     Example:
       - Call TLightForm.SaveForm. LoadForm is automatically called by AppData.

  Storing only individual controls:
     You can also save individual controls.
     Example:
        To store the status of a checkbox to an INI file use TIniFileApp.Write(MyCheckBox).

     Default value:
        The user doesn't have to provide a default value.
        If value does not exist in INI file, the value from GUI (MyCheckBox.Checked) will be used.

  Completeness:
     Most common FMX controls are supported.
     Check IsSupported() to see a list of supported controls.
     Support for more controls can be easily added with just an 'if/then'.

  OnClick execution:
     The events are executed when the component status is changed when it is
     read from the INI file ONLY IF its INI status is different than its DFM status!
     In other words, if you want to auto-execute some OnClick event, you
     will have to call the ControlOnClick(sender) after the program loaded.

     The TAction.OnExecute is NEVER executed.

  Dependencies on AppData:
     AppData global var is used to obtain the file name of the INI file.

     Therefore, before using TIniFileApp you must set the AppData.AppName var like this: AppData:= TAppData.Create('DelphiLightSaber').
     The TIniFileApp class will use AppName to automatically determine the INI file name/path which is %AppData%\AppName.Ini.
     Example: If the AppData.AppName is set to "DelphiLightSaber",
     the INI file will be "c:\Users\UserName\AppData\Roaming\DelphiLightSaber\DelphiLightSaber.ini"
     See LightCore.AppData.pas for details.
     The TIniFileApp class will also automatically save the LightCore.AppData.AppData.LastUsedFolder variable to the INI file.


  Important:
     SaveForm will fail to save the controls of a form if they have been re-parented (moved to another form). But no exception will rise.
     The new parent form will also fail to save them.
     To fix this, we need to move the controls back to their original parent (form) BEFORE we call SaveForm!

  Notices
    * DO NOT USE SELF as parameter in TIniFileFmx.Create if you call TIniFileFmx.Create in FormCreate because Self is not yet ready! But TIniFileFmx.Create(FrmMain) works.
    * LoadForm is called after the components on the form are created but BEFORE their CreateWnd is called!

  UNICODE
     INI file does not support Unicode chars. Unicode chars are replaced with '?'. Sorry. This is not a limitation in my code but in Delphi's RTL.


  ____________

  Demo code:
     procedure TCoreSv.saveBuildID;
     begin
       var INI := LightFmx.Common.IniFile.TIniFileApp.Create('SectionName');
       TRY
         INI.Write('LastID', 0);
       FINALLY
         FreeAndNil(INI);
       END;
     end;
  ____________

  Tester:
     c:\Projects\Testers\IniFile tester\Tester.dpr
     https://github.com/GabrielOnDelphi/Dephi-LightSaber-GUI_AutoSave

=============================================================================================================}

{ToDo: add support for TCheckListBox}
{ToDo: add support for TPageCtrl (active tab)}
{ToDo: add support for TMemo}
{ToDo 2: Prevent controls from firing the OnClick event (and others like this) when loading state from INI. Do it like so: set control's event handler to NIL, load its value from INI file, then set the event handler back to original value
       How can I check a checkbox without triggering the OnClick event?
       MyCheckBox.Perform(BM_SETCHECK, 1, 0);
       http://www.scalabium.com/faq/dct0012.htm }

INTERFACE

USES
   System.Classes, System.IniFiles, System.SysUtils, System.UITypes, System.UIConsts,
   FMX.Graphics, FMX.Forms, FMX.Controls, FMX.StdCtrls, FMX.NumberBox, FMX.Colors,
   FMX.ActnList, FMX.Edit, FMX.SpinBox, FMX.Menus, FMX.Types, FMX.Dialogs, FMX.ListBox,
   LightCore.INIFile, LightCore.AppData;

TYPE

 TIniFileApp = class(TIniFileEx)
  private
  protected
    procedure readCtrlPos  (Ctrl: TControl);
    procedure writeCtrlPos (Ctrl: TControl);
    procedure writeSplitter(Comp: TComponent);
    procedure readSplitter (Comp: TComponent);
  public
    ShowPositionWarn: Boolean;
    constructor Create(SectionName: string; ForcedName: string= ''); reintroduce; overload;
    function IsSupported(WinCtrl: TComponent): Boolean; virtual;
    class function AsString: string;

    procedure SaveForm (Form: TForm; AutoState: TAutoState= asPosOnly);      { Save ALL supported controls on this form }
    procedure LoadForm (Form: TForm; AutoState: TAutoState= asPosOnly);

    { Font - TFont comes from FMX.Graphics, so this pair cannot be moved down to LightCore.INIFile, which is framework-free. }
    function  Read       (CONST Ident: string; Font: TFont): Boolean;  overload;
    procedure Write      (CONST Ident: string; Font: TFont);           overload;

    { Color - TAlphaColor, because that is what FMX controls use. Kept out of LightCore.INIFile because
      the string conversion pair lives in the UI layer. }
    function  ReadColor  (CONST Ident: string; Default: TAlphaColor): TAlphaColor;
    procedure WriteColor (CONST Ident: string; Value: TAlphaColor);

    { Read/write controls directly }
    function  WriteComp  (Comp: TComponent): Boolean; virtual;
    function  ReadComp   (Comp: TComponent): Boolean; virtual;

    procedure ReadGroup  (WinCtrl: TControl);
    procedure WriteGroup (WinCtrl: TControl);
  end;


IMPLEMENTATION

USES
   System.Types, System.Math,
   LightCore.IO, LightCore.TextFile, LightCore, LightFmx.Common.AppData;


{-----------------------------------------------------------------------------------------------------------------------
   MAIN
-----------------------------------------------------------------------------------------------------------------------}
constructor TIniFileApp.Create(SectionName: string; ForcedName: string= '');                             { Open INI file for writing }
VAR Path: string;
begin
 if ForcedName= ''
 then Path:= TAppData.IniFile
 else Path:= ForcedName;

 inherited Create(SectionName, Path);
 ShowPositionWarn:= TRUE;
end;



{-----------------------------------------------------------------------------------------------------------------------
   SAVE/LOAD FORM
-----------------------------------------------------------------------------------------------------------------------}
{ Components[] yields only what the form itself OWNS, so a component created at runtime under a different owner is never saved.
  The recursion below covers anything owned further down - a frame, a custom container such as TLogVerbFilter, and their children. }
procedure TIniFileApp.SaveForm(Form: TForm; AutoState: TAutoState= asPosOnly);

  procedure WriteComponentsOf(Component: TComponent);
  VAR
    i: Integer;
    Child: TComponent;
  begin
    for i:= 0 to Component.ComponentCount-1 DO
    begin
      Child:= Component.Components[i];
      if IsSupported(Child) AND (Child.Name > '')
      then WriteComp(Child);

      { Recurse into any component that owns sub-components (frames, custom controls, etc.) }
      if Child.ComponentCount > 0
      then WriteComponentsOf(Child);
    end;
  end;

begin
  Assert(Form <> NIL);
  Assert(AutoState <> asNone, 'AutoState = asNone detected in SaveForm');

  {$IF NOT DEFINED(ANDROID) AND NOT DEFINED(IOS)}
  // Write the form size/pos.
  // On Android (and iOS), forms are always full screen, so saving/restoring position and size is pointless.
  WriteComp(Form);
  {$ENDIF}

  // Write the components
  if AutoState= asFull
  then WriteComponentsOf(Form);
end;


procedure TIniFileApp.LoadForm(Form: TForm; AutoState: TAutoState= asPosOnly);

   procedure ReadComponentsOf(Component: TComponent);
   VAR
     i: Integer;
     Child: TComponent;
   begin
     for i:= 0 to Component.ComponentCount-1 DO
     begin
       Child:= Component.Components[i];
       if IsSupported(Child) AND (Child.Name > '')
       then ReadComp(Child);

       { Recurse into any component that owns sub-components (frames, custom controls, etc.) }
       if Child.ComponentCount > 0
       then ReadComponentsOf(Child);
     end;
   end;

begin
  Assert(Form <> NIL);
  Assert(AutoState <> asNone, 'AutoState = asNone detected in LoadForm');

  {$IF NOT DEFINED(ANDROID) AND NOT DEFINED(IOS)}
  // Read the form
  ReadComp(Form);
  {$ENDIF}

  // Read form's sub-components
  if AutoState= asFull
  then ReadComponentsOf(Form);
end;



procedure TIniFileApp.WriteCtrlPos(Ctrl: TControl);
begin
 if Ctrl.InheritsFrom(TForm)
 then
  begin
   VAR Form:= TForm(Ctrl);

   { Minimized form? Don't persist its position!
     On Windows the OS parks a minimized window at -32000,-32000 and FMX mirrors that into Form.Left/Top (TWinWindowHandle.WMWindowPosChanged -> Form.SetBoundsF).
     Persisting those values would restore the form off-screen, so invisible, on next start.
     Keep the previous session's position keys untouched - they hold the last good position - and store wsNormal, because restoring an app minimized is never what the user wants (StartMinim covers that case). }
   if Form.WindowState = TWindowState.wsMinimized then
     begin
       WriteInteger(Ctrl.Name, 'WindowState', Ord(TWindowState.wsNormal));
       EXIT;
     end;

   WriteInteger(Ctrl.Name,'WindowState', Ord(Form.WindowState));     { ATENTION! This MUST be above WindowState:= wsNormal, otherwise we always save wsNormal and a maximized form is never restored as maximized }
   if Form.WindowState = TWindowState.wsMaximized                    { Unmaximize form in order to save form position correctly }
   then Form.WindowState:= TWindowState.wsNormal;

   Assert(Assigned(Form.Handle));
   Assert(Form.IsHandleAllocated);

   { Save Ctrl position }
   WriteFloat(Ctrl.Name, 'Top'   , Form.Top);
   WriteFloat(Ctrl.Name, 'Left'  , Form.Left);
   WriteFloat(Ctrl.Name, 'Width' , Form.Width);
   WriteFloat(Ctrl.Name, 'Height', Form.Height);
  end
 else
  begin
   { Save Ctrl position }
   WriteFloat(Ctrl.Owner.Name, Ctrl.Name+ '.Top'   , Ctrl.Position.Y);
   WriteFloat(Ctrl.Owner.Name, Ctrl.Name+ '.Left'  , Ctrl.Position.X);
   WriteFloat(Ctrl.Owner.Name, Ctrl.Name+ '.Width' , Ctrl.Width);
   WriteFloat(Ctrl.Owner.Name, Ctrl.Name+ '.Height', Ctrl.Height);
  end;
end;



{ ClientWidth cannot be read or written reliably here, so the form's Width is used instead. The reason was never established. }
procedure TIniFileApp.ReadCtrlPos(Ctrl: TControl);
var
  IsNonResizable: Boolean;
begin
  if Ctrl.InheritsFrom(TForm) then
    begin
      VAR Form:= TForm(Ctrl);

      { Non-resizable form?
        Don't read the size of the form if the form is not resizable. In this case the design-time size will be used.
        Note: SizeToolWin is sizable despite its name containing "Tool", so it's not in this list. }
      IsNonResizable :=
           (Form.BorderStyle = TFmxFormBorderStyle.None)
        OR (Form.BorderStyle = TFmxFormBorderStyle.ToolWindow);

      if ValueExists(Form.Name, 'Top')
      then Form.Top := ReadInteger(Form.Name, 'Top', Form.Top)             { For "normal" controls default values are ignored because of ValueExists, therefore the current window 'physical' width/height are used }
      else Form.Top := Round((Screen.Height - Form.Height) / 2);         { For forms the top/left position is calculated so that the form is centered on screen, at first startup }

      if ValueExists(Form.Name, 'Left')
      then Form.Left := ReadInteger(Form.Name, 'Left', Form.Left)
      else Form.Left := Round((Screen.Width - Form.Width) / 2);

      { We only read the width/height if it exists. Otherwise we use the design-time value. }
      if (NOT IsNonResizable) AND ValueExists(Form.Name, 'Width')
      then Form.Width := ReadInteger(Form.Name, 'Width', Form.Width);

      if (NOT IsNonResizable) AND ValueExists(Form.Name, 'Height')
      then Form.Height:= ReadInteger(Form.Name, 'Height', Form.Height);

      { Heals an INI file written before 2026.07, when a form saved while minimized persisted the OS park position -32000,-32000.
        Both coordinates that negative cannot be a real multi-monitor position, so recenter on the primary screen.
        Checked on BOTH axes: a legitimate setup with monitors left of or above the primary one never pushes Left AND Top below -8000 dp at the same time; the park position does. }
      if (Form.Left <= -8000) AND (Form.Top <= -8000) then
        begin
          Form.Top := Round((Screen.Height - Form.Height) / 2);
          Form.Left:= Round((Screen.Width  - Form.Width ) / 2);
        end;

      if ShowPositionWarn
      AND (Form.Position <> TFormPosition.Designed)
      then RAISE Exception.Create('Position is not ''poDesigned'' for form '+ Form.Name +'!');

      { Restore the window state, but never wsMinimized - an app restored minimized looks like it did not start, and an old INI file may still hold that value.
        A corrupt or out-of-range number becomes wsNormal instead of being cast blindly into the enumeration. }
      if ValueExists(Form.Name, 'WindowState') then                                          //  TWindowState = (wsNormal, wsMinimized, wsMaximized);
        if ReadInteger(Form.Name, 'WindowState', 0) = Ord(TWindowState.wsMaximized)
        then Form.WindowState:= TWindowState.wsMaximized
        else Form.WindowState:= TWindowState.wsNormal;
    end
  else
    begin
      Ctrl.Position.Y := ReadFloat (Ctrl.Owner.Name, Ctrl.Name+ '.Top'   , Ctrl.Position.Y);
      Ctrl.Position.X := ReadFloat (Ctrl.Owner.Name, Ctrl.Name+ '.Left'  , Ctrl.Position.X);
      Ctrl.Width      := ReadFloat (Ctrl.Owner.Name, Ctrl.Name+ '.Width' , Ctrl.Width);
      Ctrl.Height     := ReadFloat (Ctrl.Owner.Name, Ctrl.Name+ '.Height', Ctrl.Height);
    end
end;






{-----------------------------------------------------------------------------------------------------------------------
   READ/WRITE INDIVIDUAL CTRLS
-----------------------------------------------------------------------------------------------------------------------}
//ToDo: here make an array of supported controls (class references?) then go with InheritsFrom through the list
function TIniFileApp.WriteComp(Comp: TComponent): Boolean;                                                             { Write 'any' control to INI file }
VAR s: String;
begin
  Assert(AppData <> NIL);

  if Comp.Name = '' then
  begin
    s:= '[TIniFileApp.WriteComp] The control has no name! Class: ' + Comp.ClassName;
    if (Comp is TControl) 
	AND (TControl(Comp).Parent <> nil)
    then s:= s + '. Parent: ' + TControl(Comp).Parent.Name;
    RAISE Exception.Create(s);
  end;

  { Most controls need an Owner to determine the INI section name. TForm and TColorBox are exceptions. }
  if NOT (Comp is TForm) 
  AND NOT (Comp is TColorBox) AND (Comp.Owner = NIL)
  then RAISE Exception.Create('[TIniFileApp.WriteComp] Component has no owner: ' + Comp.Name + ' (' + Comp.ClassName + ')');

  Result:= TRUE;

  if Comp is TForm then
  begin
    WriteCtrlPos (TControl(Comp));
    //Write('FormFont', TForm(Comp).Font);
    if Comp = Application.MainForm
    then WriteString(Comp.Name, 'LastUsedFolder', AppData.LastUsedFolder); //todo: make it a parameter for TIniFileApp
  end else

  if Comp is TAction      then WriteBool(Comp.Owner.Name, Comp.Name, TAction(Comp).Checked) else
  if Comp is TCheckBox    then WriteInteger(Comp.Owner.Name, Comp.Name, Ord(TCheckBox(Comp).IsChecked)) else
  if Comp is TRadioButton then WriteBool(Comp.Owner.Name, Comp.Name, TRadioButton(Comp).IsChecked) else
  if Comp is TComboBox    then WriteInteger(Comp.Owner.Name, Comp.Name, TComboBox(Comp).ItemIndex) else
  if Comp is TNumberBox   then WriteFloat(Comp.Owner.Name, Comp.Name, TNumberBox(Comp).Value) else
  if Comp is TEdit        then WriteString(Comp.Owner.Name, Comp.Name, TEdit(Comp).Text) else  { Do not go down to TCustomEdit because I will accidentaly read the RichLog which is derived from there! }
  if Comp is TSpinBox     then WriteFloat(Comp.Owner.Name, Comp.Name, TSpinBox(Comp).Value) else
  if Comp is TTrackBar    then WriteFloat(Comp.Owner.Name, Comp.Name, TTrackBar(Comp).Value) else
  if Comp is TSplitter    then WriteSplitter(Comp) else
  if Comp is TScrollBar   then WriteFloat(Comp.Owner.Name, Comp.Name, TScrollBar(Comp).Value) else
  if Comp is TMenuItem    then WriteBool(Comp.Owner.Name, Comp.Name, TMenuItem(Comp).IsChecked) else
  if Comp is TSwitch      then WriteBool(Comp.Owner.Name, Comp.Name, TSwitch(Comp).IsChecked) else

  if Comp is TColorBox then WriteColor(Comp.Name, TColorBox(Comp).Color) else
  //if Comp is TPageControl then WriteInteger(Comp.Owner.Name, Comp.Name, TPageControl(Comp).TabIndex) else

  if Comp is TOpenDialog
  then
    begin
     s:= TOpenDialog(Comp).FileName;     { An INI file cannot hold unicode characters - the RTL turns them into '?'. Swapping them for '_' first keeps the folder name readable, and the folder is what InitialDir needs. }
     s:= ReplaceUnicodeChars(s, '_');
     if s > ''
     then WriteString (Comp.Owner.Name, Comp.Name, s);
   end else

  if Comp.InheritsFrom(TSaveDialog)
  then
    begin
     s:= TSaveDialog(Comp).FileName;     { An INI file cannot hold unicode characters - the RTL turns them into '?'. Swapping them for '_' first keeps the folder name readable, and the folder is what InitialDir needs. }
     s:= ReplaceUnicodeChars(s, '_');
     if s > ''
     then WriteString (Comp.Owner.Name, Comp.Name, s);
    end
  else
    Result:= FALSE; //RAISE Exception.Create('Unsupported control: '+ Comp.ClassName+ ', '+ Comp.Name);
end;



{ Important: call LoadForm(self) from FormPostInitialize, never from FormCreate.
  In FormCreate the canvas is not ready, so a control that sizes itself is not resized. }
function TIniFileApp.ReadComp(Comp: TComponent): Boolean;
VAR s: string;
begin
  Assert(Comp.Name <> '', '[TIniFileApp.ReadComp] The control has no name! Class: ' + Comp.ClassName);
  Result:= TRUE;

  { Read form }
  if Comp.InheritsFrom(TForm)
  then
  begin
    ReadCtrlPos(TControl(Comp));
    //ReadFont('FormFont', TForm(Comp).Font);
  end
  else
  { TColorBox uses FSection, not Owner.Name }
  if Comp is TColorBox
  then
     if ValueExists(FSection, Comp.Name)
     then TColorBox(Comp).Color:= ReadColor(Comp.Name, TColorBox(Comp).Color)
     else 
  else
   begin
    { All other controls need an Owner }
    if Comp.Owner = NIL
    then RAISE Exception.Create('[TIniFileApp.ReadComp] Component has no owner: ' + Comp.Name + ' (' + Comp.ClassName + ')');

    if ValueExists(Comp.Owner.Name, Comp.Name) then
    begin
      if Comp is TAction         then TAction(Comp).Checked        := ReadBool(Comp.Owner.Name, Comp.Name, FALSE) else
      if Comp is TCheckBox       then TCheckBox(Comp).IsChecked    := ReadInteger(Comp.Owner.Name, Comp.Name, 0) <> 0 else
      if Comp is TRadioButton    then TRadioButton(Comp).IsChecked := ReadBool(Comp.Owner.Name, Comp.Name, False) else
      if Comp is TComboBox       then TComboBox(Comp).ItemIndex    := ReadInteger(Comp.Owner.Name, Comp.Name, 0) else
      if Comp is TSpinBox        then TSpinBox(Comp).Value         := ReadFloat(Comp.Owner.Name, Comp.Name, 0) else
      if Comp is TEdit           then TEdit(Comp).Text             := ReadString(Comp.Owner.Name, Comp.Name, '') else
      if Comp is TNumberBox      then TNumberBox(Comp).Value       := ReadFloat(Comp.Owner.Name, Comp.Name, 0) else
      if Comp is TTrackBar       then TTrackBar(Comp).Value        := ReadFloat(Comp.Owner.Name, Comp.Name, 0) else
      if Comp is TSplitter       then ReadSplitter(Comp) else
      if Comp is TScrollBar      then TScrollBar(Comp).Value       := ReadFloat(Comp.Owner.Name, Comp.Name, 0) else
      if Comp is TMenuItem       then TMenuItem(Comp).IsChecked    := ReadBool(Comp.Owner.Name, Comp.Name, False) else
      if Comp is TSwitch         then TSwitch(Comp).IsChecked      := ReadBool(Comp.Owner.Name, Comp.Name, False) else
      if Comp is TOpenDialog
      then
      begin
        s:= ReadString(Comp.Owner.Name, Comp.Name, '');
        if DirectoryExists(ExtractFilePath(s))
        then TOpenDialog(Comp).InitialDir:= ExtractFilePath(s);
      end
      else
      if Comp is TSaveDialog
      then
      begin
        s:= ReadString(Comp.Owner.Name, Comp.Name, '');
        if DirectoryExists(ExtractFilePath(s))
        then TSaveDialog(Comp).InitialDir:= ExtractFilePath(s);
      end
      else
        Result:= FALSE;
     end;
  end;
end;


{ Optimization trick: the most common/used controls are on top of the list. This way we have a higher chance to exit faster the list, without going through all lines }
function TIniFileApp.IsSupported(WinCtrl: TComponent): Boolean;
begin
  Result := WinCtrl is TRadioButton
    or (WinCtrl is TCheckBox)
    or (WinCtrl is TAction)
    or (WinCtrl is TSpinBox)
    or (WinCtrl is TEdit)
    or (WinCtrl is TNumberBox)
    or (WinCtrl is TComboBox)
    or (WinCtrl is TTrackBar)
    or (WinCtrl is TScrollBar)
    or (WinCtrl is TMenuItem)
    or (WinCtrl is TSwitch)
    or (WinCtrl is TSplitter);
    //or (WinCtrl is TPageControl)
    //or (WinCtrl is TFontDialog)
    //or (WinCtrl is TOpenDialog)
    //or (WinCtrl is TSaveDialog)
    //or (WinCtrl is TColorBox)	
    //or (WinCtrl is TToggleSwitch);	
end;









{---------------
   CHILDREN
----------------}
{ Writes every supported control (checkbox, radio button, ...) found in a panel, group box or other container. }
procedure TIniFileApp.WriteGroup(WinCtrl: TControl);
VAR i: Integer;
begin
 for i:= 0 to WinCtrl.ControlsCount-1 DO
   if IsSupported(WinCtrl.Controls[i]) AND (WinCtrl.Controls[i].Name > '')
   then WriteComp(WinCtrl.Controls[i]);
end;


{ The section name is automatically retrieved from WinCtrl.Name }
procedure TIniFileApp.ReadGroup(WinCtrl: TControl);
VAR i: Integer;
begin
 for i:= 0 to WinCtrl.ControlsCount-1 DO
   if IsSupported(WinCtrl.Controls[i]) AND (WinCtrl.Controls[i].Name > '')
   then ReadComp(WinCtrl.Controls[i]);
end;

















{-----------------------------------------------------------------------------------------------------------------------
   SPLITTER

   Two keys: 'Name' is the position of the splitter, 'Name.PanelSize' is the size of the panel beside it.
   FMX puts an aligned splitter back beside its panel, so only the size of the panel can bring the splitter back.
   The first key is still written: ReadComp reads only a control that has it, and an older build of the program reads nothing else.
   Only the aligns Left, Right, Top and Bottom are supported.
   The VCL twin: LightVcl.Common.IniFile.pas.
-----------------------------------------------------------------------------------------------------------------------}

function isSideways(Splitter: TSplitter): Boolean;
begin
  Result:= Splitter.Align in [TAlignLayout.Left, TAlignLayout.Right];
end;


{ The panel that the user resizes with this splitter, or NIL. The same place as in TSplitter.FindObject (FMX.StdCtrls.pas), which is private.
  Unlike there, a hidden splitter finds its hidden panel. }
function findSplitterPanel(Splitter: TSplitter): TControl;
VAR
  i: Integer;
  P: TPointF;
begin
  if Splitter.Parent = NIL then EXIT(NIL);

  { # A point just outside the splitter, on the side of the panel }
  P:= Splitter.Position.Point;
  case Splitter.Align of
    TAlignLayout.Left  : P.X:= P.X - 1 - Splitter.Margins.Left;
    TAlignLayout.Right : P.X:= P.X + 1 + Splitter.Margins.Right  + Splitter.Width;
    TAlignLayout.Top   : P.Y:= P.Y - 1 - Splitter.Margins.Top;
    TAlignLayout.Bottom: P.Y:= P.Y + 1 + Splitter.Margins.Bottom + Splitter.Height;
  else
    EXIT(NIL);
  end;

  { # The control there }
  for i:= 0 to Splitter.Parent.ChildrenCount - 1 do
    if (Splitter.Parent.Children[i] is TControl)
    AND (Splitter.Parent.Children[i] <> Splitter) then
      begin
        Result:= TControl(Splitter.Parent.Children[i]);
        if (Result.Align = Splitter.Align)
        AND (Result.Visible = Splitter.Visible)
        AND Result.Margins.MarginRect(Result.BoundsRect).Contains(P)
        then EXIT;
      end;
  Result:= NIL;
end;


{ Gives the panel its new size and moves the splitter, and every other control with the same Align further inside, with it.
  The outer edge of the panel stays where it is.
  FMX aligns by itself when it can, in the order of the positions. So each control gets the place where FMX puts it too, computed before the first change. }
procedure resizeSplitterPanel(Splitter: TSplitter; Panel: TControl; NewSize: Single);
VAR
  Available, Delta, PanelPos: Single;
  Inner: TArray<TControl>;
  InnerPos: TArray<Single>;
  Maximized: Boolean;
  C: TControl;
  i: Integer;
begin
  { # Keep the splitter inside the parent: the form can be smaller than on the day of the save.
      Not in a maximized form: the form may not have its large size yet. }
  Maximized:= (Splitter.Root <> NIL)
          AND (Splitter.Root.GetObject is TCommonCustomForm)
          AND (TCommonCustomForm(Splitter.Root.GetObject).WindowState = TWindowState.wsMaximized);
  Available:= 0;
  if Splitter.Parent is TControl then
    if isSideways(Splitter)
    then Available:= TControl(Splitter.Parent).Width
    else Available:= TControl(Splitter.Parent).Height
  else
    if Splitter.Parent is TCommonCustomForm then
      if isSideways(Splitter)
      then Available:= TCommonCustomForm(Splitter.Parent).ClientWidth
      else Available:= TCommonCustomForm(Splitter.Parent).ClientHeight;
  if (Available > 0) AND NOT Maximized then
    begin
      if isSideways(Splitter)
      then Available:= Available - Splitter.Width
      else Available:= Available - Splitter.Height;
      NewSize:= Min(NewSize, Max(1, Available - Splitter.MinSize));
    end;

  { # The new places }
  if isSideways(Splitter)
  then begin Delta:= NewSize - Panel.Width;  PanelPos:= Panel.Position.X; end
  else begin Delta:= NewSize - Panel.Height; PanelPos:= Panel.Position.Y; end;
  if Splitter.Align in [TAlignLayout.Right, TAlignLayout.Bottom]
  then Delta:= -Delta;

  for i:= 0 to Splitter.Parent.ChildrenCount - 1 do
    if Splitter.Parent.Children[i] is TControl then
      begin
        C:= TControl(Splitter.Parent.Children[i]);
        if (C <> Panel) AND (C.Align = Splitter.Align) then
          case Splitter.Align of
            TAlignLayout.Left  : if C.Position.X > PanelPos then begin Inner:= Inner + [C]; InnerPos:= InnerPos + [C.Position.X + Delta]; end;
            TAlignLayout.Right : if C.Position.X < PanelPos then begin Inner:= Inner + [C]; InnerPos:= InnerPos + [C.Position.X + Delta]; end;
            TAlignLayout.Top   : if C.Position.Y > PanelPos then begin Inner:= Inner + [C]; InnerPos:= InnerPos + [C.Position.Y + Delta]; end;
            TAlignLayout.Bottom: if C.Position.Y < PanelPos then begin Inner:= Inner + [C]; InnerPos:= InnerPos + [C.Position.Y + Delta]; end;
          end;
      end;

  { # Resize and move }
  if isSideways(Splitter)
  then Panel.Width := NewSize
  else Panel.Height:= NewSize;
  case Splitter.Align of
    TAlignLayout.Right : Panel.Position.X:= PanelPos + Delta;
    TAlignLayout.Bottom: Panel.Position.Y:= PanelPos + Delta;
  end;
  for i:= 0 to High(Inner) do
    if isSideways(Splitter)
    then Inner[i].Position.X:= InnerPos[i]
    else Inner[i].Position.Y:= InnerPos[i];
end;


procedure TIniFileApp.writeSplitter(Comp: TComponent);
VAR
  Splitter: TSplitter;
  Panel: TControl;
  Size: Single;
begin
  Splitter:= Comp as TSplitter;
  if NOT (Splitter.Align in [TAlignLayout.Left, TAlignLayout.Right, TAlignLayout.Top, TAlignLayout.Bottom]) then EXIT;

  if isSideways(Splitter)
  then WriteFloat(Comp.Owner.Name, Comp.Name, Splitter.Position.X)
  else WriteFloat(Comp.Owner.Name, Comp.Name, Splitter.Position.Y);

  Panel:= findSplitterPanel(Splitter);
  if Panel = NIL then EXIT;
  if isSideways(Splitter)
  then Size:= Panel.Width
  else Size:= Panel.Height;
  if Size > 0                      { A panel dragged shut: the key keeps the last size it had while it was open }
  then WriteFloat(Comp.Owner.Name, Comp.Name + '.PanelSize', Size);
end;



procedure TIniFileApp.readSplitter(Comp: TComponent);
VAR
  Panel: TControl;
  Size: Single;
begin
  Size:= ReadFloat(Comp.Owner.Name, Comp.Name + '.PanelSize', 0);
  if Size > 0 then
    begin
      Panel:= findSplitterPanel(Comp as TSplitter);
      if Panel <> NIL
      then resizeSplitterPanel(TSplitter(Comp), Panel, Size);
      EXIT;
    end;

  { An INI file without the size of the panel }
  if TControl(Comp).Align = TAlignLayout.Left
  then TControl(Comp).Position.X:= ReadFloat(Comp.Owner.Name, Comp.Name, TControl(Comp).Position.X)
  else
    if TControl(Comp).Align = TAlignLayout.Top
    then TControl(Comp).Position.Y:= ReadFloat(Comp.Owner.Name, Comp.Name, TControl(Comp).Position.Y);
end;





{ Returns the entire content of the default INI file, as string.
  Don't forget to force the app to save its INI file to disk before loading the file. }             { Old name: IniFileToString }
class function TIniFileApp.AsString: string;
begin
  Result:= StringFromFile(AppData.IniFile);
end;



{ Returns FALSE when the INI file holds no font - and then the Font object passed in is left untouched. }
function TIniFileApp.Read(CONST Ident: string; Font: TFont): Boolean;
begin
  Assert(Ident <> '', '[TIniFileApp.Read] Ident cannot be empty');
  Assert(Font <> NIL, '[TIniFileApp.Read] Font cannot be nil');

  Result:= ValueExists(FSection, Ident+ 'Name');
  if Result then
  begin
    Font.Family := ReadString  (FSection, Ident+ 'Name',  'Arial');
    Font.Size   := ReadFloat   (FSection, Ident+ 'Size',  8);       { Write() stores Size with WriteFloat (FMX TFont.Size is Single). ReadInteger would fail on fractional sizes (e.g. '10.5') and silently fall back to 8. }
    Font.Style  := TFontStyles(BYTE(ReadInteger(FSection, Ident+ 'Style', 0)));
  end;
end;


procedure TIniFileApp.Write(CONST Ident: string; Font: TFont);
begin
  Assert(Ident <> '', '[TIniFileApp.Write] Ident cannot be empty');
  Assert(Font <> NIL, '[TIniFileApp.Write] Font cannot be nil');

  WriteString (FSection, Ident,           '');  { Marker so the font can be found by identifier. Otherwise filtered out by TIniFileVCL.Read: if ValueExists(FSection, Comp.Name) }
  WriteString (FSection, Ident + 'Name',  Font.Family);
  WriteFloat  (FSection, Ident + 'Size',  Font.Size);
  WriteInteger(FSection, Ident + 'Style', Byte(Font.Style));
end;




{---------------
   COLORS
----------------}
{ The only caller inside this unit is WriteComp/ReadComp for TColorBox, whose Color property is a TAlphaColor - in FMX.Colors.pas. }
function TIniFileApp.ReadColor(CONST Ident: string; Default: TAlphaColor): TAlphaColor;
VAR
  Stored: string;
begin
  Assert(Ident <> '', '[TIniFileApp.ReadColor] Ident cannot be empty');

  Stored:= ReadString(FSection, Ident, '');
  if Stored = '' then EXIT(Default);

  { A leading 'cl' means the file was written back when colours were stored as TColor: those values went through ColorToString, whose names all carry the VCL 'cl' prefix.
    AlphaColorToString never emits one - it strips the 'cla' prefix and writes 'Black', 'Red', ... or '#AARRGGBB' - and no FMX colour name starts with 'Cl', so the prefix identifies the old format with no ambiguity.
    Such a name MUST go through the old parser.
    StringToAlphaColor does not fail on 'clBlack': IdentToAlphaColor in System.UIConsts.pas deliberately rewrites 'clXxxx' into 'claXxxx', which returns opaque black $FF000000 where $00000000 was what actually got stored.
    A name only ever reached the file with its alpha byte at 0, so reloading the stored bits beats adopting the RTL's convention.
    Plain '$xxxxxxxx' values from the old code need no special case - StringToAlphaColor falls through to StrToInt64 for them, in System.UIConsts.pas. }
  if SameText(Copy(Stored, 1, 2), 'cl')
  then Result:= TAlphaColor(StringToColor(Stored))
  else Result:= StringToAlphaColor(Stored);
end;


procedure TIniFileApp.WriteColor(CONST Ident: string; Value: TAlphaColor);
begin
  Assert(Ident <> '', '[TIniFileApp.WriteColor] Ident cannot be empty');
  WriteString(FSection, Ident, AlphaColorToString(Value));
end;



end.


