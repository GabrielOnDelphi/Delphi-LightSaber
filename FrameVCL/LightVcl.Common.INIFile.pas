UNIT LightVcl.Common.IniFile;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
  Same as LightCore.INIFile but adds support for forms to save themselves to disk.
  Ini file name/file path is automatically calculated.
--------------------------------------------------------------------------------------------------------------

  Self saving forms:
     Using SaveForm/LoadForm, a form with lots of controls (like checkboxes/radiobuttons) can save its status
     to disk on shutdown and resume exactly from where it left on application startup.
     Example:
       - Call TLightForm.SaveForm. LoadForm is automatically called by AppData.

  Storing only individual controls:
     You can also save individual controls.
     Example:
        To store the status of a checkbox to a INI file use TIniFileApp.Write(MyCheckBox).

     Default value:
        The user doesn't have to provide a default value.
        If value does not exist in INI file, the value from GUI (MyCheckBox.Checked) will be used.

  Completeness:
     Most common VCL controls are supported.
     Check IsSupported() to see a list of supported controls.
     Support for more controls can be easily added with just an 'if/then'.

  OnClick execution:
     Reading a control from the INI file fires its OnClick only when the INI value differs from the DFM value.
     So if you need an OnClick to run every time, call ControlOnClick(Sender) yourself after the program has loaded.

     The TAction.OnExecute is NEVER executed.

  Dependencies on AppData:
     AppData global var is used to obtain the file name of the INI file.

     Therefore, before using TIniFileApp you must set the AppData.AppName var like this: AppData:= TAppData.Create('DelphiLightSaber').
     The TIniFileApp class will use AppName to automatically determine the INI file name/path which is %AppData%\AppName.Ini.
     Example: If the AppData.AppName is set to "DelphiLightSaber",
     the ini file will be "c:\Users\UserName\AppData\Roaming\DelphiLightSaber\DelphiLightSaber.ini"
     See LightCore.AppData.pas for details.
     The TIniFileApp class will also automatically save the LightCore.AppData.AppData.LastUsedFolder variable to the INI file.


  Important:
     SaveForm will fail to save the controls of a form if they have been re-parented (moved to another form). But no exception will rise.
     The new parent form will also fail to save them.
     To fix this, we need to move the controls back to their original parent (form) BEFORE we call SaveForm!

  Notices
    * DO NOT USE SELF as parameter in TIniFileVCL.Create if you call TIniFileVCL.Create in FormCreate because the Self is not yet ready! But TIniFileVCL.Create(FrmMain) works.
    * LoadForm is called after the components on the form are created but BEFORE their CreateWnd is called!

  UNICODE
     INI file does not support unicode chars. Unicode chars are replaced with '?'.
     Sorry. This is not a limitation in my code but in Delphi's RTL.


  ____________

  Demo code:
     procedure TCoreSv.saveBuildID;
     begin
       var INI := LightVcl.Common.IniFile.TIniFileApp.Create('SectionName');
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
{ToDo 2: Prevent controls from firing the OnClick event (and others like this) when loading its state from INI.
       Do it like so: set control's event handler to NIL, load its value from INI file
       then set the event handler back to original value.
       How can I check a checkbox without triggering of OnClick event?
       MyCheckBox.Perform(BM_SETCHECK, 1, 0);
       http://www.scalabium.com/faq/dct0012.htm }

INTERFACE

USES
   System.Classes, System.IniFiles, System.SysUtils, System.Types, System.UITypes,
   Vcl.Graphics, Vcl.Forms, Vcl.FileCtrl, Vcl.Menus, Vcl.ExtCtrls, Vcl.NumberBox, Vcl.ComCtrls, Vcl.WinXCtrls, Vcl.Samples.Spin, Vcl.ActnList, Vcl.Dialogs, Vcl.Controls, Vcl.StdCtrls,
   LightCore.INIFile, LightCore.AppData;

{$WARN GARBAGE OFF}              {Silence the: 'W1011 Text after final END' warning }

TYPE
 TIniFileApp = class(TIniFileEx)    //todo: rename this to  TIniFileCommon
  protected
    procedure readCtrlPos  (Ctrl: TControl);
    procedure writeCtrlPos (Ctrl: TControl);
    procedure writeSplitter(Comp: TComponent);
    procedure readSplitter (Comp: TComponent);
    function  monitorPPI   (CONST Bounds: TRect): Integer; virtual;           { The scale of the monitor that holds most of Bounds, or of the nearest one. A test overrides it, to simulate a second monitor }
  public
    ShowPositionWarn: Boolean;

    constructor Create(SectionName: string; ForcedName: string = ''); reintroduce; overload;

    function IsSupported(WinCtrl: TComponent): Boolean; virtual;
    class function AsString: string;

    procedure SaveForm (Form: TForm; AutoState: TAutoState = asPosOnly);      { Save ALL supported controls on this form }
    procedure LoadForm (Form: TForm; AutoState: TAutoState = asPosOnly);

    { Font - this requires VCL framework so it cannot be moved to LightCore.INIFile }
    function  Read  (CONST Ident: string; Font: TFont): Boolean;  overload;
    procedure Write (CONST Ident: string; Font: TFont);           overload;

    { Color - this requires VCL framework so it cannot be moved to LightCore.INIFile }
    function  ReadColor  (CONST Ident: string; Default: TColor): TColor;
    procedure WriteColor (CONST Ident: string; Value: TColor);

    { Read/write controls directly }
    function  WriteComp (Comp: TComponent): Boolean; virtual;
    function  ReadComp  (Comp: TComponent): Boolean; virtual;

    procedure ReadGroup  (WinCtrl: TWinControl);
    procedure WriteGroup (WinCtrl: TWinControl);
  end;


IMPLEMENTATION

USES
   Winapi.Windows, LightCore.IO, LightCore.TextFile, LightCore, LightVcl.Common.CenterControl;


{-----------------------------------------------------------------------------------------------------------------------
   CONSTRUCTOR
-----------------------------------------------------------------------------------------------------------------------}
constructor TIniFileApp.Create(SectionName: string; ForcedName: string = '');
VAR
  Path: string;
begin
  if SectionName = ''
  then raise Exception.Create('TIniFileApp.Create: Empty SectionName');

  if ForcedName = ''
  then Path:= TAppDataCore.IniFile
  else Path:= ForcedName;

  inherited Create(SectionName, Path);
  ShowPositionWarn:= TRUE;
end;


{-----------------------------------------------------------------------------------------------------------------------
   SAVE/LOAD FORM

   Save ALL supported controls on this form.

   Note:
     Components[] yields only the components that are OWNED by the form, so a component created at run time and given some other owner is never saved.
     Components owned by a CHILD are saved: WriteComponentsOf recurses into anything that owns sub-components - frames, and custom controls such as TLogVerbFilter.
-----------------------------------------------------------------------------------------------------------------------}
procedure TIniFileApp.SaveForm(Form: TForm; AutoState: TAutoState = asPosOnly);

  procedure WriteComponentsOf(Component: TComponent);
  VAR
    i: Integer;
    Child: TComponent;
  begin
    for i:= 0 to Component.ComponentCount - 1 do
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
  if Form = NIL
  then raise Exception.Create('TIniFileApp.SaveForm: Form is nil');

  if AutoState = asNone
  then raise Exception.Create('TIniFileApp - SaveForm called when AutoState = asNone');

  WriteComp(Form);
  if AutoState = asFull
  then WriteComponentsOf(Form);
end;


procedure TIniFileApp.LoadForm(Form: TForm; AutoState: TAutoState = asPosOnly);

  procedure ReadComponentsOf(Component: TComponent);
  VAR
    i: Integer;
    Child: TComponent;
  begin
    for i:= 0 to Component.ComponentCount - 1 do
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
  if Form = NIL
  then raise Exception.Create('TIniFileApp.LoadForm: Form parameter cannot be nil');

  if AutoState = asNone
  then raise Exception.Create('TIniFileApp - LoadForm called when AutoState = asNone');

  ReadComp(Form);
  if AutoState = asFull
  then ReadComponentsOf(Form);
end;


{-----------------------------------------------------------------------------------------------------------------------
   WRITE CONTROL POSITION

   DPI normalisation: positions/sizes are stored as 96-DPI canonical pixels so the same INI is portable
   across machines with different scale factors AND between non-DPI-aware and PerMonitorV2 builds.
   For a form, the key PPI holds the scale the numbers were converted from. The position needs it, see formPosition in ReadCtrlPos.
-----------------------------------------------------------------------------------------------------------------------}
procedure TIniFileApp.WriteCtrlPos(Ctrl: TControl);
VAR
  SavedState: TWindowState;

  { Convert a current-DPI pixel value to its 96-DPI canonical equivalent for INI storage.
    MulDiv (Winapi.Windows) multiplies in 64-bit and rounds to nearest, so a 1px control at 144 PPI saves as 1 (not 0) and the round-trip stays stable.
    Negative values are legitimate for multi-monitor Left/Top, and MulDiv's signed arithmetic handles them.
    Ctrl.CurrentPPI (TControl.GetCurrentPPI, Vcl.Controls.pas): for a control that has a window, on a scaled form, it is the DPI Windows reports for that window (GetDpiForWindow); a control with no window returns the PPI stored in the control (FCurrentPPI), not Screen.PixelsPerInch. }
  function Canonical(Value: Integer): Integer;
  begin
    Result:= MulDiv(Value, 96, Ctrl.CurrentPPI);
  end;

  { The state the form should come back in. Never wsMinimized: an application that restores itself minimized looks like it did not start at all, and AppData.StartMinim is the setting for that - not an accident of how the user happened to close the program.
    GetWindowPlacement reports the state that is still there behind a minimized window: WPF_RESTORETOMAXIMIZED (Winapi.Windows) means the window goes back to maximized when restored.
    Position and size need no extra care: TWinControl.UpdateBounds (Vcl.Controls.pas) reads rcNormalPosition and not GetWindowRect while the window is iconic, so Left/Top/Width/Height hold the last normal position and never the -32000,-32000 park position. In FMX the OS park position IS mirrored straight into Form.Left/Top - that bug does not exist here.

    KNOWN LIMIT, pre-existing and NOT fixed here: rcNormalPosition is in WORKSPACE coordinates for a top-level window without WS_EX_TOOLWINDOW - its origin is the top-left of the work area, not of the screen.
    With the taskbar docked at the TOP or LEFT edge those two origins differ, and UpdateBounds copies the value into FLeft/FTop verbatim, so a form saved while minimized reloads shifted by the taskbar size and creeps a little further each time.
    It does not happen with the default bottom taskbar. Microsoft describes exactly this failure:
    https://learn.microsoft.com/en-us/windows/win32/api/winuser/ns-winuser-windowplacement }
  function StateToPersist: TWindowState;
  VAR Placement: TWindowPlacement;
  begin
    Result:= TForm(Ctrl).WindowState;
    if Result <> wsMinimized then EXIT;

    Result:= wsNormal;
    if NOT TForm(Ctrl).HandleAllocated then EXIT;   { No handle -> nothing to ask the OS about }

    { Nested ifs, not a single AND: Placement.flags must not be read unless the call actually
      succeeded, and nesting guarantees that no matter what $BOOLEVAL is set to in this unit. }
    Placement.length:= SizeOf(Placement);
    if GetWindowPlacement(TForm(Ctrl).Handle, Placement) then
      if (Placement.flags AND WPF_RESTORETOMAXIMIZED) <> 0
      then Result:= wsMaximized;
  end;

begin
  Assert(Ctrl <> NIL, 'TIniFileApp.WriteCtrlPos: Ctrl is nil');

  if Ctrl.InheritsFrom(TForm) then
    begin
      { Capture window state BEFORE unmaximizing, otherwise wsMaximized is never persisted }
      SavedState:= StateToPersist;

      { Unmaximize form in order to save form position correctly }
      if TForm(Ctrl).WindowState = wsMaximized
      then TForm(Ctrl).WindowState:= wsNormal;

      WriteInteger(Ctrl.Name, 'WindowState', Ord(SavedState));

      { Save form position (DPI-canonical 96) }
      WriteInteger(Ctrl.Name, 'Top',    Canonical(Ctrl.Top));
      WriteInteger(Ctrl.Name, 'Left',   Canonical(Ctrl.Left));
      WriteInteger(Ctrl.Name, 'Width',  Canonical(Ctrl.Width));
      WriteInteger(Ctrl.Name, 'Height', Canonical(Ctrl.Height));
      WriteInteger(Ctrl.Name, 'PPI',    Ctrl.CurrentPPI);
    end
  else
    begin
      { Save control position relative to owner (DPI-canonical 96) }
      WriteInteger(Ctrl.Owner.Name, Ctrl.Name + '.Top',    Canonical(Ctrl.Top));
      WriteInteger(Ctrl.Owner.Name, Ctrl.Name + '.Left',   Canonical(Ctrl.Left));
      WriteInteger(Ctrl.Owner.Name, Ctrl.Name + '.Width',  Canonical(Ctrl.Width));
      WriteInteger(Ctrl.Owner.Name, Ctrl.Name + '.Height', Canonical(Ctrl.Height));
    end;
end;


{-----------------------------------------------------------------------------------------------------------------------
   READ CONTROL POSITION

   Note: For Vcl.Forms, LightVcl.Visual.AppDataForm, we cannot read/write the ClientWidth.
   We need to use Width instead.
-----------------------------------------------------------------------------------------------------------------------}
procedure TIniFileApp.ReadCtrlPos(Ctrl: TControl);
VAR
  IsNonResizable: Boolean;
  FormPos: TPoint;

  { Reverse of Canonical: scale a 96-DPI INI value up to the current DPI for use on the control. }
  function FromCanonical(Value: Integer): Integer;
  begin
    Result:= MulDiv(Value, Ctrl.CurrentPPI, 96);
  end;

  { Read an INI key whose value is stored as 96-DPI canonical pixels, returning a value in the current DPI.
    Default is supplied in CURRENT DPI, because every caller passes Ctrl.Top / Ctrl.Width / ... and those are already in current DPI.
    We pre-canonicalise the default before handing it to ReadInteger, so that when the key is missing FromCanonical scales it straight back to the original Default.
    Without that pre-scaling a missing key would INFLATE the control by CurrentPPI/96 - by 1.5x on a 144 PPI display. }
  function ReadCanonical(CONST Section, Key: string; Default: Integer): Integer;
  begin
    Result:= FromCanonical(ReadInteger(Section, Key, MulDiv(Default, 96, Ctrl.CurrentPPI)));
  end;

  { The saved position of the form, in screen pixels.
    The new form is still on the main monitor, so CurrentPPI is the scale of the main monitor. A form that was closed on a monitor with another scale needs the scale of THAT monitor (the key PPI): with the wrong one, Left 1920 at 100 % becomes 2880 at 150 %.
    The key counts only when the monitor at that place still has the saved scale. Otherwise (no key, another scale, another PC, a build that is not DPI-aware) the position follows CurrentPPI. }
  function formPosition: TPoint;
  VAR
    SavedPPI: Integer;
    Bounds: TRect;
  begin
    Result.X:= ReadInteger(Ctrl.Name, 'Left', 0);
    Result.Y:= ReadInteger(Ctrl.Name, 'Top',  0);

    SavedPPI:= ReadInteger(Ctrl.Name, 'PPI', 0);
    if (SavedPPI > 0)
    AND (SavedPPI <> Ctrl.CurrentPPI)
    AND (Ctrl.Parent = NIL) then                 { The position of an embedded form is not a place on the screen }
      begin
        Bounds.Left  := MulDiv(Result.X, SavedPPI, 96);
        Bounds.Top   := MulDiv(Result.Y, SavedPPI, 96);
        Bounds.Width := MulDiv(ReadInteger(Ctrl.Name, 'Width',  MulDiv(Ctrl.Width,  96, Ctrl.CurrentPPI)), SavedPPI, 96);
        Bounds.Height:= MulDiv(ReadInteger(Ctrl.Name, 'Height', MulDiv(Ctrl.Height, 96, Ctrl.CurrentPPI)), SavedPPI, 96);
        if monitorPPI(Bounds) = SavedPPI
        then EXIT(Bounds.TopLeft);
      end;

    Result.X:= FromCanonical(Result.X);
    Result.Y:= FromCanonical(Result.Y);
  end;

begin
  Assert(Ctrl <> NIL, 'TIniFileApp.ReadCtrlPos: Ctrl is nil');

  if Ctrl.InheritsFrom(TForm) then
    begin
      { Don't read the size of a form that is not resizable - keep its design-time size. }
      IsNonResizable:=
           (TForm(Ctrl).BorderStyle = bsNone)
        OR (TForm(Ctrl).BorderStyle = bsSingle)
        OR (TForm(Ctrl).BorderStyle = bsDialog)
        OR (TForm(Ctrl).BorderStyle = bsToolWindow);

      { Read position. With no position in the INI, center the form on the main form's monitor (multi-monitor safe) }
      if ValueExists(Ctrl.Name, 'Top')
	  AND ValueExists(Ctrl.Name, 'Left') then
        begin
          FormPos:= formPosition;
          Ctrl.SetBounds(FormPos.X, FormPos.Y, Ctrl.Width, Ctrl.Height);     { One move. When the form lands on a monitor with another scale, CurrentPPI is the scale of that monitor from here on, and the size below uses it }
        end
      else
        begin
          if Application.MainForm <> NIL then
            begin
              VAR WorkArea: TRect:= Application.MainForm.Monitor.WorkareaRect;
              Ctrl.Top := WorkArea.Top  + ((WorkArea.Height - Ctrl.Height) div 2);
              Ctrl.Left:= WorkArea.Left + ((WorkArea.Width  - Ctrl.Width)  div 2);
            end
          else
            begin
              Ctrl.Top := (Screen.Height - Ctrl.Height) DIV 2;
              Ctrl.Left:= (Screen.Width  - Ctrl.Width)  DIV 2;
            end;
        end;

      { Read size only for resizable forms and only if value exists.
        Using 0 as default would corrupt the form size. }
      if (NOT IsNonResizable) AND ValueExists(Ctrl.Name, 'Width')
      then Ctrl.Width:= FromCanonical(ReadInteger(Ctrl.Name, 'Width', Ctrl.Width));
      //todo: !!!!!!!!!!!!!!!! use Ctrl.width instead of 0 and get rid of ValueExists

      if (NOT IsNonResizable)
      //AND ValueExists(Ctrl.Name, 'Height')
      then Ctrl.Height:= ReadCanonical(Ctrl.Name, 'Height', Ctrl.Height);   { ReadCanonical (not FromCanonical(ReadInteger)) - the default is in CURRENT DPI and must be pre-canonicalised, otherwise a missing key on a HiDPI display inflates the height by CurrentPPI/96 }

      { A change of monitor above makes Windows send WM_DPICHANGED, and TCustomForm.WMDpiChanged then takes the bounds that Windows proposes }
      if ValueExists(Ctrl.Name, 'PPI')
      AND ValueExists(Ctrl.Name, 'Top') AND ValueExists(Ctrl.Name, 'Left')
      AND ((Ctrl.Left <> FormPos.X) OR (Ctrl.Top <> FormPos.Y))
      then Ctrl.SetBounds(FormPos.X, FormPos.Y, Ctrl.Width, Ctrl.Height);

      { Validate form position setting }
      if ShowPositionWarn
      AND (TForm(Ctrl).Position <> poDesigned)
      then raise Exception.Create('Form.Position is not ''poDesigned'' for form ' + Ctrl.Name + '!');

      { Restore the window state, but never wsMinimized - that would start the application invisible. INI files written by earlier versions still hold that value, which is why the guard has to live on the READ side as well as on the write side.
        Do NOT cast the stored integer straight into TWindowState. An explicit value typecast is not range-checked - measured: a stored 99 arrives as WindowState=99 even with range checking ON.
        TCustomForm.SetWindowState (Vcl.Forms.pas) then indexes ShowCommands: array[TWindowState] of Integer with that value. }
      if ValueExists(Ctrl.Name, 'WindowState') then
        if ReadInteger(Ctrl.Name, 'WindowState', 0) = Ord(wsMaximized)
        then TForm(Ctrl).WindowState:= wsMaximized
        else TForm(Ctrl).WindowState:= wsNormal;
    end
  else
    begin
      { Read control position - the control's current value is the default }
      Ctrl.Top   := ReadCanonical(Ctrl.Owner.Name, Ctrl.Name + '.Top',    Ctrl.Top);
      Ctrl.Left  := ReadCanonical(Ctrl.Owner.Name, Ctrl.Name + '.Left',   Ctrl.Left);
      Ctrl.Width := ReadCanonical(Ctrl.Owner.Name, Ctrl.Name + '.Width',  Ctrl.Width);
      Ctrl.Height:= ReadCanonical(Ctrl.Owner.Name, Ctrl.Name + '.Height', Ctrl.Height);
    end;
end;


function TIniFileApp.monitorPPI(CONST Bounds: TRect): Integer;
begin
  Result:= Screen.MonitorFromRect(Bounds, mdNearest).PixelsPerInch;
end;


{-----------------------------------------------------------------------------------------------------------------------
   WRITE COMPONENT

   Write a supported control to INI file.
   Returns True if the control type is supported and was written.
-----------------------------------------------------------------------------------------------------------------------}
function TIniFileApp.WriteComp(Comp: TComponent): Boolean;
VAR s: string;
begin
  Assert(AppDataCore <> NIL, 'TIniFileApp.WriteComp: AppDataCore is not initialized');

  if Comp.Name = '' then
    begin
      s:= 'TIniFileApp.WriteComp: The control has no name! Class: ' + Comp.ClassName;
      if Comp.InheritsFrom(TControl) 
	  AND (TControl(Comp).Parent <> NIL)
      then s:= s + '. Parent: ' + TControl(Comp).Parent.Name;
      raise Exception.Create(s);
    end;

  Result:= TRUE;

  { Form }
  if Comp.InheritsFrom(TForm) then
    begin
      WriteCtrlPos(TControl(Comp));
      if Comp = Application.MainForm then
        begin
         // Font. All other forms will use main form's font
          Write('MainFormFont', TForm(Comp).Font);
          WriteString(Comp.Name, 'LastUsedFolder', AppDataCore.LastUsedFolder);
        end;
    end

  { Actions }
  else if Comp.InheritsFrom(TAction)
  then WriteBool(Comp.Owner.Name, Comp.Name, TAction(Comp).Checked)

  { Checkboxes }
  else if Comp.InheritsFrom(TCheckBox)
  then WriteInteger(Comp.Owner.Name, Comp.Name, Ord(TCheckBox(Comp).State))

  { Radio buttons }
  else if Comp.InheritsFrom(TRadioButton)
  then WriteBool(Comp.Owner.Name, Comp.Name, TRadioButton(Comp).Checked)

  { Combo boxes }
  else if Comp.InheritsFrom(TCustomComboBox)
  then WriteInteger(Comp.Owner.Name, Comp.Name, TCustomComboBox(Comp).ItemIndex)

  { Number boxes }
  else if Comp.InheritsFrom(TNumberBox)
  then WriteFloat(Comp.Owner.Name, Comp.Name, TNumberBox(Comp).Value)

  { Labeled edits }
  else if Comp.InheritsFrom(TCustomLabeledEdit)
  then WriteString(Comp.Owner.Name, Comp.Name, TCustomLabeledEdit(Comp).Text)

  else if Comp.InheritsFrom(TLabeledEdit)
  then WriteString(Comp.Owner.Name, Comp.Name, TLabeledEdit(Comp).Text)

  { Edit boxes - Don't go down to TCustomEdit to avoid RichLog }
  else if Comp.InheritsFrom(TEdit)
  then WriteString(Comp.Owner.Name, Comp.Name, TEdit(Comp).Text)

  { Spin edits }
  else if Comp.InheritsFrom(TSpinEdit)
  then WriteInteger(Comp.Owner.Name, Comp.Name, TSpinEdit(Comp).Value)

  { Page controls }
  else if Comp.InheritsFrom(TPageControl)
  then WriteInteger(Comp.Owner.Name, Comp.Name, TPageControl(Comp).ActivePageIndex)

  { Hot keys }
  else if Comp.InheritsFrom(THotKey)
  then WriteInteger(Comp.Owner.Name, Comp.Name, THotKey(Comp).HotKey)

  { Radio groups }
  else if Comp.InheritsFrom(TRadioGroup)
  then WriteInteger(Comp.Owner.Name, Comp.Name, TRadioGroup(Comp).ItemIndex)

  { Track bars }
  else if Comp.InheritsFrom(TTrackBar)
  then WriteInteger(Comp.Owner.Name, Comp.Name, TTrackBar(Comp).Position)

  { Shapes (color) }
  else if Comp.InheritsFrom(TShape)
  then WriteColor(Comp.Name, TShape(Comp).Brush.Color)

  { Color dialogs }
  else if Comp.InheritsFrom(TColorDialog)
  then WriteColor(Comp.Name, TColorDialog(Comp).Color)

  { Splitters }
  else if Comp.InheritsFrom(TSplitter)
  then WriteSplitter(Comp)

  { File list boxes }
  else if Comp.InheritsFrom(TFileListBox)
  then WriteString(Comp.Owner.Name, Comp.Name, TFileListBox(Comp).FileName)

  { Scroll bars }
  else if Comp.InheritsFrom(TScrollBar)
  then WriteInteger(Comp.Owner.Name, Comp.Name, TScrollBar(Comp).Position)

  { Menu items }
  else if Comp.InheritsFrom(TMenuItem)
  then WriteBool(Comp.Owner.Name, Comp.Name, TMenuItem(Comp).Checked)

  { Toggle switches }
  else if Comp.InheritsFrom(TToggleSwitch)
  then WriteBool(Comp.Owner.Name, Comp.Name, TToggleSwitch(Comp).State = tssOn)

  { Open dialogs - handle unicode limitation }
  else if Comp.InheritsFrom(TOpenDialog) then
    begin
      s:= TOpenDialog(Comp).FileName;     { NOTE: an INI file cannot hold unicode chars - they come back as '?'. Any other character is better, so we substitute '_': if the file name is mangled we can at least recover the FOLDER name, which ReadComp uses for InitialDir. }
      s:= ReplaceUnicodeChars(s, '_');
      if s <> ''
      then WriteString(Comp.Owner.Name, Comp.Name, s);
    end

  { Save dialogs - handle unicode limitation }
  else if Comp.InheritsFrom(TSaveDialog) then
    begin
      s:= TSaveDialog(Comp).FileName;     { NOTE: an INI file cannot hold unicode chars - they come back as '?'. Any other character is better, so we substitute '_': if the file name is mangled we can at least recover the FOLDER name, which ReadComp uses for InitialDir. }
      s:= ReplaceUnicodeChars(s, '_');
      if s <> ''
      then WriteString(Comp.Owner.Name, Comp.Name, s);
    end

  { Font dialogs }
  else if Comp.InheritsFrom(TFontDialog)
  then Write(Comp.Name, TFontDialog(Comp).Font)

  { Directory list boxes }
  else if Comp.InheritsFrom(TDirectoryListBox)
  then WriteString(Comp.Owner.Name, Comp.Name, TDirectoryListBox(Comp).Directory)

  else
    Result:= FALSE;
end;


{-----------------------------------------------------------------------------------------------------------------------
   READ COMPONENT

   Read a supported control from INI file.
   Returns True if the control type is supported and was read.
-----------------------------------------------------------------------------------------------------------------------}
function TIniFileApp.ReadComp(Comp: TComponent): Boolean;
VAR
  s: string;
  Index: Integer;
begin
  if Comp.Name = ''
  then raise Exception.Create('TIniFileApp.ReadComp: The control has no name! Class: ' + Comp.ClassName);

  Result:= TRUE;

  { Read form }
  if Comp.InheritsFrom(TForm) then
    begin
      { Warning: Main menu is not shown if form is set to bsDialog }
      if (TForm(Comp).Menu <> NIL) 
	  AND (TForm(Comp).BorderStyle = bsDialog)
      then TAppDataCore.LogWarn('TIniFileApp.ReadComp: '+ Comp.Name+ ': the main menu will not appear because the form is set to bsDialog.');

      ReadCtrlPos(TControl(Comp));

      if Comp = Application.MainForm then
        begin
          Read('MainFormFont', TForm(Comp).Font);
          AppDataCore.LastUsedFolder:= ReadString(Comp.Name, 'LastUsedFolder', '');
        end;
    end

  { Read controls - only if value exists in INI }
  else if ValueExists(Comp.Owner.Name, Comp.Name) then
    begin
      { Warning: Setting action's properties won't invoke its events. So, the OnExecute assigned to this action will not be executed. We have to call it manually otherwise (if there is a checkbox assigned to this action) its OnClick event (not the one of the action) will be triggered by gui.  Details: https://stackoverflow.com/questions/46253875/taction-onexecute-is-not-executed }
      if Comp.InheritsFrom(TAction)
      then TAction(Comp).Checked:= ReadBool(Comp.Owner.Name, Comp.Name, False)

      { Checkboxes }
      else 
	  if Comp.InheritsFrom(TCheckBox)
      then TCheckBox(Comp).State:= TCheckBoxState(ReadInteger(Comp.Owner.Name, Comp.Name, 0))

      { Radio buttons }
      else 
	  if Comp.InheritsFrom(TRadioButton) then
        begin
         { https://stackoverflow.com/questions/47476603/major-flaw-radio-buttons-are-not-correctly-set-while-the-form-is-invisible
           https://community.embarcadero.com/blogs/entry/the-hidden-dangers-of-tradiobuttontabstop-37987
           Reason: A random radiobtn might be clicked when the user navigates with Tab  }
          if TRadioButton(Comp).TabStop 
          AND NOT TRadioButton(Comp).Checked  // Delphi will force TabStop to true if the control is checked
          then raise Exception.Create('TabStop should not be true for ' + Comp.Name + ' on ' + Comp.Owner.Name);
          TRadioButton(Comp).Checked:= ReadBool(Comp.Owner.Name, Comp.Name, FALSE);
        end

      { Spin edits }
      else 
	  if Comp is TSpinEdit
      then TSpinEdit(Comp).Value:= ReadInteger(Comp.Owner.Name, Comp.Name, 0)

      { Edit boxes }
      else 
	  if Comp.InheritsFrom(TEdit)
      then TEdit(Comp).Text:= ReadString(Comp.Owner.Name, Comp.Name, '')

      { Number boxes }
      else 
	  if Comp.InheritsFrom(TNumberBox)
      then TNumberBox(Comp).Value:= ReadFloat(Comp.Owner.Name, Comp.Name, 0)

      { Labeled edits }
      else if Comp.InheritsFrom(TLabeledEdit)
      then TLabeledEdit(Comp).Text:= ReadString(Comp.Owner.Name, Comp.Name, '')

      else 
	  if Comp.InheritsFrom(TCustomLabeledEdit)
      then TCustomLabeledEdit(Comp).Text:= ReadString(Comp.Owner.Name, Comp.Name, '')

      { Scroll bars }
      else 
	  if Comp.InheritsFrom(TScrollBar)
      then TScrollBar(Comp).Position:= ReadInteger(Comp.Owner.Name, Comp.Name, 0)

      { Page controls }
      else 
	  if Comp.InheritsFrom(TPageControl) then
        begin
          Index:= ReadInteger(Comp.Owner.Name, Comp.Name, 0);
          { An INI file of an older version can hold the index of a tab that no longer exists. ActivePageIndex would then show no page at all, so the page set in the DFM stays. -1 is valid: no page was active }
          if Index < TPageControl(Comp).PageCount
          then TPageControl(Comp).ActivePageIndex:= Index;
        end

      { Hot keys }
      else 
	  if Comp.InheritsFrom(THotKey)
      then THotKey(Comp).HotKey:= ReadInteger(Comp.Owner.Name, Comp.Name, 0)

      { Filter combo boxes - special handling for FileList update }
      else 
	  if Comp.InheritsFrom(TFilterComboBox) 
	  then
        begin
          Index:= ReadInteger(Comp.Owner.Name, Comp.Name, 0);
          if Index < TFilterComboBox(Comp).Items.Count     { See TCustomComboBox below }
          then TFilterComboBox(Comp).ItemIndex:= Index;    // the ItemIndex is changed but the FileList is not informed about the change...
          if TFilterComboBox(Comp).FileList <> NIL
          then TFilterComboBox(Comp).FileList.Mask := TFilterComboBox(Comp).Mask; // ...so we need this
        end

      { Combo boxes }
      else if Comp.InheritsFrom(TCustomComboBox) then
        begin
          Index:= ReadInteger(Comp.Owner.Name, Comp.Name, 0);
          { An INI file of an older version can hold the index of a line that no longer exists. Then the line set in the DFM stays. -1 is valid: nothing was selected.
            Microsoft documents that such an index clears the selection (CB_SETCURSEL). Windows 11 keeps the selection }
          if Index < TCustomComboBox(Comp).Items.Count
          then TCustomComboBox(Comp).ItemIndex:= Index;
        end

      { Radio groups }
      else if Comp.InheritsFrom(TRadioGroup)
      then TRadioGroup(Comp).ItemIndex:= ReadInteger(Comp.Owner.Name, Comp.Name, 0)

      { Track bars }
      else if Comp.InheritsFrom(TTrackBar)
      then TTrackBar(Comp).Position:= ReadInteger(Comp.Owner.Name, Comp.Name, 0)

      { Splitters }
      else if Comp.InheritsFrom(TSplitter)
      then ReadSplitter(Comp)

      { Menu items }
      else if Comp.InheritsFrom(TMenuItem)
      then TMenuItem(Comp).Checked:= ReadBool(Comp.Owner.Name, Comp.Name, FALSE)

      { Toggle switches }
      else if Comp.InheritsFrom(TToggleSwitch) then
        begin
          if ReadBool(Comp.Owner.Name, Comp.Name, FALSE)
          then TToggleSwitch(Comp).State:= tssOn
          else TToggleSwitch(Comp).State:= tssOff;
        end

      { Directory list boxes }
      else if Comp.InheritsFrom(TDirectoryListBox) then
        begin
          s:= ReadString(Comp.Owner.Name, Comp.Name, '');
          if DirectoryExists(s)
          then TDirectoryListBox(Comp).Directory:= s;
        end

      { Color dialogs }
      else if Comp.InheritsFrom(TColorDialog)
      then TColorDialog(Comp).Color:= ReadColor(Comp.Name, 0)

      { Open dialogs }
      else if Comp.InheritsFrom(TOpenDialog) then
        begin
          s:= ReadString (Comp.Owner.Name, Comp.Name, GetMyDocuments);  { NOTE: INI file does not support unicode chars }
          if DirectoryExists(ExtractFilePath(s))
          then TOpenDialog(Comp).InitialDir:= ExtractFilePath(s);
        end

      { Save dialogs }
      else if Comp.InheritsFrom(TSaveDialog) then
        begin
          s:= ReadString(Comp.Owner.Name, Comp.Name, GetMyDocuments);
          if DirectoryExists(ExtractFilePath(s))
          then TSaveDialog(Comp).InitialDir:= ExtractFilePath(s);
        end

      { Font dialogs }
      else if Comp.InheritsFrom(TFontDialog)
      then Read(Comp.Name, TFontDialog(Comp).Font)

      { Shapes (color) }
      else if Comp.InheritsFrom(TShape)
      then TShape(Comp).Brush.Color:= ReadColor(Comp.Name, 0)

      { File list boxes }
      else if Comp.InheritsFrom(TFileListBox) then
        begin
          s:= ReadString(Comp.Owner.Name, Comp.Name, '');
          if FileExists(s)
          then TFileListBox(Comp).FileName:= s;
        end

      else
        Result:= FALSE;
    end;
end;


{-----------------------------------------------------------------------------------------------------------------------
   IS SUPPORTED

   Returns True if the control type is supported for INI read/write.
   Optimization: Most common controls are at the top of the list for faster exit.
-----------------------------------------------------------------------------------------------------------------------}
function TIniFileApp.IsSupported(WinCtrl: TComponent): Boolean;
begin
  Result:= WinCtrl.InheritsFrom(TRadioButton)
        OR WinCtrl.InheritsFrom(TCheckBox)
        OR WinCtrl.InheritsFrom(TAction)
        OR WinCtrl.InheritsFrom(TSpinEdit)
        OR WinCtrl.InheritsFrom(TEdit)
        OR WinCtrl.InheritsFrom(TNumberBox)
        OR WinCtrl.InheritsFrom(TLabeledEdit)
        OR WinCtrl.InheritsFrom(TMenuItem)
        OR WinCtrl.InheritsFrom(TFilterComboBox)
        OR WinCtrl.InheritsFrom(TCustomLabeledEdit)
        OR WinCtrl.InheritsFrom(TCustomComboBox)
        OR WinCtrl.InheritsFrom(TTrackBar)
        OR WinCtrl.InheritsFrom(TScrollBar)
        OR WinCtrl.InheritsFrom(TDirectoryListBox)
        OR WinCtrl.InheritsFrom(TFileListBox)
        OR WinCtrl.InheritsFrom(TPageControl)
        OR WinCtrl.InheritsFrom(TRadioGroup)
        OR WinCtrl.InheritsFrom(TSplitter)
        OR WinCtrl.InheritsFrom(TFontDialog)
        OR WinCtrl.InheritsFrom(TOpenDialog)
        OR WinCtrl.InheritsFrom(TSaveDialog)
        OR WinCtrl.InheritsFrom(TColorDialog)
        { TFrame must NOT be listed here: WriteComp/ReadComp have no TFrame branch, so a whitelisted frame would fall through to TIniFileVCL.WriteComp's 'Unsupported control' raise on every asFull save. Frame CHILDREN are persisted by the ComponentCount recursion in SaveForm/LoadForm, which does not depend on IsSupported. }
        OR WinCtrl.InheritsFrom(THotKey)
        OR WinCtrl.InheritsFrom(TShape)
        OR WinCtrl.InheritsFrom(TToggleSwitch);
end;


{-----------------------------------------------------------------------------------------------------------------------
   READ/WRITE GROUP

   Read/write all supported items (checkboxes, radioboxes, etc) found in a panel/groupbox/etc.
-----------------------------------------------------------------------------------------------------------------------}
procedure TIniFileApp.WriteGroup(WinCtrl: TWinControl);
VAR i: Integer;
begin
  if WinCtrl = NIL
  then raise Exception.Create('TIniFileApp.WriteGroup: WinCtrl parameter cannot be nil');

  for i:= 0 to WinCtrl.ControlCount - 1 do
    if IsSupported(WinCtrl.Controls[i]) AND (WinCtrl.Controls[i].Name > '')
    then WriteComp(WinCtrl.Controls[i]);
end;


procedure TIniFileApp.ReadGroup(WinCtrl: TWinControl);
VAR
  i: Integer;
begin
  if WinCtrl = NIL
  then raise Exception.Create('TIniFileApp.ReadGroup: WinCtrl parameter cannot be nil');

  for i:= 0 to WinCtrl.ControlCount - 1 do
    if IsSupported(WinCtrl.Controls[i]) AND (WinCtrl.Controls[i].Name > '')
    then ReadComp(WinCtrl.Controls[i]);
end;


{-----------------------------------------------------------------------------------------------------------------------
   SPLITTER

   Note: TSplitter is a TGraphicControl, not TWinControl.

   Two keys: 'Name' is the position of the splitter, 'Name.PanelSize' is the size of the panel beside it, at 96 PPI.
   VCL puts an aligned splitter back beside its panel, so only the size of the panel can bring the splitter back.
   The first key is still written: ReadComp reads only a control that has it, and an older build of the program reads nothing else.
   The FMX twin: LightFmx.Common.IniFile.pas.
-----------------------------------------------------------------------------------------------------------------------}
procedure TIniFileApp.writeSplitter(Comp: TComponent);
VAR
  Splitter: TSplitter;
  Size: Integer;
begin
  Splitter:= Comp as TSplitter;
  case Splitter.Align of
    alLeft, alRight : WriteInteger(Comp.Owner.Name, Comp.Name, Splitter.Left);
    alTop,  alBottom: WriteInteger(Comp.Owner.Name, Comp.Name, Splitter.Top);
  end;

  Size:= GetSplitterPanelSize(Splitter);
  if Size > 0                      { A panel dragged shut: the key keeps the last size it had while it was open }
  then WriteInteger(Comp.Owner.Name, Comp.Name + '.PanelSize', MulDiv(Size, 96, Splitter.CurrentPPI));
end;


{ An INI file without the size of the panel: the panel keeps its design size }
procedure TIniFileApp.readSplitter(Comp: TComponent);
VAR
  Splitter: TSplitter;
  Size: Integer;
begin
  Splitter:= Comp as TSplitter;
  Size:= ReadInteger(Comp.Owner.Name, Comp.Name + '.PanelSize', 0);
  if Size > 0
  then SetSplitterPanelSize(Splitter, MulDiv(Size, Splitter.CurrentPPI, 96));
end;


{-----------------------------------------------------------------------------------------------------------------------
   AS STRING

   Returns the entire content of the default INI file as a string.
   Don't forget to force the app to save its INI file to disk before calling this.
-----------------------------------------------------------------------------------------------------------------------}
class function TIniFileApp.AsString: string;
VAR
  IniPath: string;
begin
  IniPath:= TAppDataCore.IniFile;
  if NOT FileExists(IniPath)
  then raise Exception.Create('TIniFileApp.AsString: INI file does not exist: ' + IniPath);

  Result:= StringFromFile(IniPath);
end;


{-----------------------------------------------------------------------------------------------------------------------
   FONT

   Read/Write font properties to INI file.
   If the INI file does not contain font information, Read returns FALSE
   and no modification is done to the Font object.
-----------------------------------------------------------------------------------------------------------------------}
function TIniFileApp.Read(CONST Ident: string; Font: TFont): Boolean;
begin
  if Ident = ''
  then raise Exception.Create('TIniFileApp.Read(Font): Ident parameter cannot be empty');

  if Font = NIL
  then raise Exception.Create('TIniFileApp.Read(Font): Font parameter cannot be nil');

  Result:= ValueExists(FSection, Ident + 'Name');
  if Result then
    begin
      Font.Name   := ReadString(FSection, Ident + 'Name', 'Arial');
      Font.CharSet:= TFontCharSet(ReadInteger(FSection, Ident + 'CharSet', 0));
      Font.Color  := TColor(ReadInteger(FSection, Ident + 'Color', 0));
      Font.Size   := ReadInteger(FSection, Ident + 'Size', 8);
      Font.Style  := TFontStyles(Byte(ReadInteger(FSection, Ident + 'Style', 0)));
    end;
end;


procedure TIniFileApp.Write(CONST Ident: string; Font: TFont);
begin
  if Ident = ''
  then raise Exception.Create('TIniFileApp.Write(Font): Ident parameter cannot be empty');

  if Font = NIL
  then raise Exception.Create('TIniFileApp.Write(Font): Font parameter cannot be nil');

  WriteString (FSection, Ident,  '');      // I need this here so I can find the font by its identifier (name). Otherwise it will be filtered out by TIniFileVCL.Read: if ValueExists(FSection, Comp.Name) then
  WriteString(FSection, Ident + 'Name', Font.Name);
  WriteInteger(FSection, Ident + 'CharSet', Font.CharSet);
  WriteInteger(FSection, Ident + 'Color', Font.Color);
  WriteInteger(FSection, Ident + 'Size', Font.Size);
  WriteInteger(FSection, Ident + 'Style', Byte(Font.Style));
end;


{-----------------------------------------------------------------------------------------------------------------------
   COLORS
-----------------------------------------------------------------------------------------------------------------------}
function TIniFileApp.ReadColor(CONST Ident: string; Default: TColor): TColor;
begin
  if Ident = ''
  then raise Exception.Create('TIniFileApp.ReadColor: Ident parameter cannot be empty');

  Result:= StringToColor(ReadString(FSection, Ident, ColorToString(Default)));
end;


procedure TIniFileApp.WriteColor(CONST Ident: string; Value: TColor);
begin
  if Ident = ''
  then raise Exception.Create('TIniFileApp.WriteColor: Ident parameter cannot be empty');

  WriteString(FSection, Ident, ColorToString(Value));
end;


end.
