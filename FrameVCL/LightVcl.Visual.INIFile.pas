UNIT LightVcl.Visual.INIFile;

{=============================================================================================================
   2026.01
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  Extension of TIniFileApp.
  Same functionality as TIniFileApp but it adds support for own VCL controls (like LightVcl.Visual.PathEdit)
=======================================================================================================================}

INTERFACE

USES
   System.Classes, System.SysUtils, System.IniFiles,
   Vcl.Forms, Vcl.Controls,
   LightVcl.Common.Dialogs, LightVcl.Common.IniFile, LightCore.INIFile, LightVcl.Visual.AppDataForm;

TYPE
 TIniFileVCL = class(TIniFileApp)   
  public
    function IsSupported(WinCtrl: TComponent): Boolean; override;

    function WriteComp(Comp: TComponent): Boolean; override;
    function ReadComp (Comp: TComponent): Boolean; override;
  end;

{ These add support for custom (cubic) VCL controls }
procedure SaveForm (Form: TLightForm);
procedure LoadForm (Form: TLightForm);


IMPLEMENTATION

USES
   LightVcl.Visual.FloatSpinEdit, LightVcl.Visual.FileListBox, LightVcl.Visual.SpinEdit, LightVcl.Visual.SpinEditDelayed, LightVcl.Visual.PathEdit, LightVcl.Visual.ListBox,
   LightVcl.Common.CenterControl, LightCore.AppData, LightVcl.Visual.AppData, LightVcl.Common.LogViewer, LightCore.LogTypes;





{-----------------------------------------------------------------------------------------------------------------------
   READ/WRITE INDIVIDUAL CTRLS
   We handle here components of LightSaber library.
   Classic VCL components are handled by "inherited"
-----------------------------------------------------------------------------------------------------------------------}
function TIniFileVCL.WriteComp(Comp: TComponent): Boolean;                                    { Write 'any' control to INI file }
begin
  Result:= inherited WriteComp(Comp);
  if Result then EXIT;                                                                        { We handled this component in the parent class. Nothing to do here. }

  if Comp.InheritsFrom(TlightPathEdit)
  then WriteString(Comp.Owner.Name, Comp.Name, TlightPathEdit(Comp).Path) else

  if Comp.InheritsFrom(TCubicSpinEditSplit)
  then WriteInteger (Comp.Owner.Name, Comp.Name, TCubicSpinEditSplit(Comp).Value) else

  if Comp.InheritsFrom(TLightFloatSpinEdit)
  then WriteFloat(Comp.Owner.Name, Comp.Name, TLightFloatSpinEdit(Comp).Value) else

  if Comp.InheritsFrom(TLogViewer)                                                              { This MUST be before InheritsFrom(TTrackBar) }
  then WriteInteger(Comp.Owner.Name, Comp.Name, ord(TLogViewer(Comp).Verbosity)) else

  if Comp.InheritsFrom(TCubicListBox)
  then WriteInteger (Comp.Owner.Name, Comp.Name, TCubicListBox(Comp).SelectedItemI) else

  if Comp.InheritsFrom(TLightFileList)
  then WriteString(Comp.Owner.Name, Comp.Name, TLightFileList(Comp).SelectedItem)

  else
    RAISE Exception.Create('Unsupported control: '+ Comp.ClassName+ ', '+ Comp.Name);

  Result:= TRUE;
end;



function TIniFileVCL.ReadComp(Comp: TComponent): Boolean;
VAR s: string;
begin
  Assert(Comp.Name > '', 'TIniFileVCL-The control has no name! Class: '+ Comp.ClassName);
  Result:= inherited ReadComp(Comp);
  if Result then
   begin
     { We handled this component in the parent class. Nothing to do here...
       ...except for TCubicSpinEditD: it descends from TSpinEdit, so the PARENT class loaded its Value.
       Setting Value fired Change, which started the delayed-event timer. Stop the timer here, otherwise
       OnChanged fires ~Delay ms after the value was loaded from the INI file (see warning in LightVcl.Visual.SpinEditDelayed). }
     if Comp.InheritsFrom(TCubicSpinEditD)
     then TCubicSpinEditD(Comp).StopTimer;
     EXIT;
   end;

  { Read controls }
  if ValueExists(Comp.Owner.Name, Comp.Name) then
   begin
     if Comp.InheritsFrom(TLogViewer)     { This MUST be before InheritsFrom(TTrackBar) }
     then TLogViewer(Comp).Verbosity:= TLogVerbLvl(ReadInteger(Comp.Owner.Name, Comp.Name, 0))
     else

     if Comp.InheritsFrom(TLightFloatSpinEdit)
     then TLightFloatSpinEdit (Comp).Value := ReadFloat(Comp.Owner.Name, Comp.Name, 0)
     else

     if Comp.InheritsFrom(TCubicSpinEditSplit)
     then TCubicSpinEditSplit (Comp).Value := ReadInteger(Comp.Owner.Name, Comp.Name, 0)
     else

     if Comp.InheritsFrom(TlightPathEdit)
     then TlightPathEdit (Comp).Path := Self.ReadString (Comp.Owner.Name, Comp.Name, Appdata.AppFolder)
     else

     if Comp.InheritsFrom(TCubicListBox)
     then TCubicListBox (Comp).SelectItemSafe(Self.ReadInteger (Comp.Owner.Name, Comp.Name, 0))
     else

     {NOTE! The last item will be selected only if the TlightPathEdit associated with this component was read from INI before this. For this, make sure that the TlightPathEdit appears in the DFM before this component. A simply cut and paste for this component (in form designed) is enough. }
     if Comp.InheritsFrom(TLightFileList)
     then
      begin
       s:= ReadString (Comp.Owner.Name, Comp.Name, '');
       if FileExists(s)
       then TLightFileList (Comp).SelectItem(s)
      end
     else
       RAISE exception.Create('Unsupported control: '+ Comp.ClassName+ ', '+ Comp.Name);

     Result:= TRUE;
   end;
end;


{ Optimization trick: the most common/used controls are on top of the list. This way we have a higher chance to exit faster the list, without going through all lines }
function TIniFileVCL.IsSupported(WinCtrl: TComponent): Boolean;
begin
 Result:= inherited IsSupported(WinCtrl)
       OR WinCtrl.InheritsFrom (TCubicSpinEditSplit)
       OR WinCtrl.InheritsFrom (TlightPathEdit)
       OR WinCtrl.InheritsFrom (TLightFloatSpinEdit)
       OR WinCtrl.InheritsFrom (TLightFileList)
       OR WinCtrl.InheritsFrom (TCubicListBox)
       OR WinCtrl.InheritsFrom (TCubicSpinEditD)
       OR WinCtrl.InheritsFrom (TLogViewer)  //Note: The "master" of the verbosity events is the Grid not the trackbar
       ;
end;









{-----------------------------------------------------------------------------------------------------------------------
   MAIN

   Load/Save all controls on this form to their initial state.

   Parameters:
         OnlyFormPos=False  ->  Save all supported controls on this form
         OnlyFormPos=True   ->  It will only save the position of the form (only Left/Top, no width/height/WndState)
-----------------------------------------------------------------------------------------------------------------------}

procedure SaveForm(Form: TLightForm);
VAR
   IniFile: TIniFileVCL;
begin
  if (AppData <> NIL)
  AND TAppDataCore.Initializing
  AND (Form = Application.MainForm) then
   begin
    if TAppDataCore.RunningHome
    then MessageError('Closing application while still initializing!');
    Exit; // We don't save anything if the start up was improper!
   end;

  IniFile:= TIniFileVCL.Create(Form.Name);
  TRY
   TRY
     IniFile.SaveForm(Form, Form.AutoState);
   EXCEPT
     ON EIniFileexception DO
       if AppData <> NIL
       then AppData.LogWarn('Cannot save INI file: '+ IniFile.FileName);
   END;
  FINALLY
    FreeAndNil(IniFile);
  END;
end;


{ It also does:
    * LoadForm will also set the font for all forms to be the same as the font of the MainForm.
    * If the form is out of screen, LoadForm will also bring the form back to screen.
  TLightForm.LoadForm calls this one. }
procedure LoadForm(Form: TLightForm);
VAR
   IniFile: TIniFileVCL;
begin
  { If AppData exists, let it deal with the font }
  if AppData = NIL then
    if (Application.MainForm <> NIL)     { Set font only for secondary forms }
    AND (Form <> Application.MainForm)
    then Form.Font:= Application.MainForm.Font;

  { The saved position is kept on screen only with poDesigned, and TIniFileApp.ReadCtrlPos raises for any other value.
    The two-parameter TLightForm.Create sets it, but a form created through the one-parameter virtual constructor (Application.CreateForm, TFormClass.Create, which is how AppData creates forms) still has the Position of its DFM here.
    No-op for a form that is already poDesigned. Otherwise TCustomForm.SetPosition recreates a window handle that already exists (Vcl.Forms.pas). }
  Form.Position:= poDesigned;

  IniFile:= TIniFileVCL.Create(Form.Name);
  TRY
   TRY
     IniFile.LoadForm(Form, Form.AutoState);
   EXCEPT
     ON EIniFileException DO
       if AppData <> NIL
       then AppData.LogWarn('Cannot load INI file: '+ IniFile.FileName);
   END;
  FINALLY
    FreeAndNil(IniFile);
  END;

  CorrectFormPositionDesktop(Form); // Form is off screen?
end;





end.
