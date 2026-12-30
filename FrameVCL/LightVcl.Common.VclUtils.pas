UNIT LightVcl.Common.VclUtils;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Utility functions for VCL components.

   Includes:
     - Control/Form positioning and focus management
     - Menu and action visibility control
     - Control-to-image capture
     - Design-time debugging helpers (inheritance tree, state inspection)

   See also:
      LightVcl.Common.Window.pas

   Tester:
      c:\Projects\DLG Book Demo Projects\Show VCL inheritance tree\
=============================================================================================================}

INTERFACE

USES
   Winapi.Windows,  Winapi.Messages,
   System.TypInfo, System.Classes, System.SysUtils,
   Vcl.StdCtrls, Vcl.Menus, Vcl.ActnList, Vcl.ComCtrls, Vcl.Controls, Vcl.Forms, Vcl.Imaging.PngImage, Vcl.Graphics, Vcl.NumberBox, Vcl.Samples.Spin;


TYPE
  { Interposer: Control that exposes the Canvas property.
    It can be used to access TPanel's canvas property for example }
  TCustomControlEx= class(TCustomControl)
   public
      property Canvas;
   end;


{=============================================================================================================
   MENUS & ACTIONS
=============================================================================================================}
 procedure MenuVisibility    (Item: TMenuItem;       Enabled, Visible: Boolean);
 procedure SetChildVisibility(ParentMenu: TMenuItem; Enabled, Visible: Boolean); overload; { Change the visibility for all children of ParentMenu }
 procedure SetChildVisibility(ParentMenu: TMenuItem; Visible: Boolean);          overload;

 function  AddSubMenu        (ParentMenu: TMenuItem; CONST Caption: string; Event: TNotifyEvent): TMenuItem;  { Add a sub-menu item to a menu item. Also returns a pointer to that menu. I don't have to free it. The owner will free it. }
 procedure RemoveSubmenus    (ParentMenu: TMenuItem);

 { Actions }
 function  HasAction         (Component: TComponent): Boolean;                   { Returns true if this component (TMenuItem, TButton), etc has an action assigned to it. }
 procedure ActionVisibility  (Item: TAction; Show: Boolean);


{=============================================================================================================
   FORM
=============================================================================================================}
 procedure AlignCaptionToLeft(Handle: HWND);                                     { Align caption of the specified control to left. Example of usage: AlignCaptionToLeft(Button1.Handle)) }
 procedure ScrollAppTitle    (DirectionLeft: Boolean);                           { use it in a timer set it at 250ms }
 procedure ScrollFormCaption (Form: TForm);                                      { use it in a timer set it at 250ms }


{=============================================================================================================
   TControl
=============================================================================================================}
 procedure BlinkControl      (Control: TControl);                                { Makes the specified control to blink 5 times, to attract user's attention }
 function  CreateControl     (ControlClass: TControlClass; const ControlName: string; Parent: TWinControl; X, Y, W, H: Integer): TControl;
 procedure EnableDisable     (Control: TWinControl; Enable: Boolean);            { Enable/disable all controls in the specified control }
 function  FindControlAtPos  (ScreenPos: TPoint): TControl;
 function  FindSubcontrolAtPos(Control: TControl; ScreenPos, AClientPos: TPoint): TControl;
 procedure PushControlDown   (BottomCtrl, TopControl: TControl);                 { Makes sure that BottomCtrl is under the TopControl control. Useful to set splitters under their conected controls }    { old name: SetCtrlUnder }
 { Focus }
 function  CanFocus          (Control: TWinControl): Boolean;
 procedure SetFocus          (Control: TWinControl);

 procedure RefreshNow(Ctrl: TControl);


{=============================================================================================================
   CAPTURE CONTROL
=============================================================================================================}
 function  CopyControl2Bitmap (Control: TWinControl): TBitmap;    { Copy the image of a VCL control (tbutton, tmemo, tcalendar) to a bitmap }
 function  CopyControl2Png    (Control: TWinControl): TPngImage;
 procedure CopyParentImage    (Control: TControl; Dest: TCanvas);
 procedure CopyClientArea     (Control: TWinControl; Target: TBitmap);   { The client area as it stands on the screen now, with its child windows and without its border. The window must be visible. }


{=============================================================================================================
   DESIGN TIME DEBUGGING
=============================================================================================================}
 function ShowComponentState (Component: TComponent): string;
 function ShowControlState   (Control: TControl): string;
 function ShowInheritanceTree(Control: TControl): string;

 { PageControl / CheckBox helpers }
 function  SetActivePage     (PageControl: TPageControl; CONST PageName: string): TTabSheet;   { Set the active tab for the specified PageControl, but instead of using an index we use a string }
 procedure ToggleCheckbox    (CheckBox: TCheckBox; BasedOn: TButtonControl);     { Disable and uncheck CheckBox if BasedOn is checked }

 { Number boxes }
 function  ValueInLimits     (Spin: TSpinEdit): Integer;   overload;             { The value of the box, inside its MinValue..MaxValue, also while the user still types in it }
 function  ValueInLimits     (Box: TNumberBox): Extended;  overload;

 { Rich edit }
 function  RichEditLineHeight(Font: TFont): Integer;                             { Height in pixels of one text line in a rich edit with this font }

 { A rich edit does not tell how high its last line is. LastLineHeight = 0: as one line in the font of the control. Give the height when the text has another font. }
 function  RichEditTextHeight(RichEdit: TRichEdit; LastLineHeight: Integer = 0): Integer;          { Height in pixels of the whole text at the present width, without the border and the space above the first line }
 function  RichEditWholeLinesHeight(RichEdit: TRichEdit; LastLineHeight: Integer = 0): Integer;    { Client height at which the lower edge cuts no line in two: the lines that fit into the present client height, at least one line. The text must not be scrolled. }


IMPLEMENTATION
USES
   System.Math, LightCore.AppData, VclUtilsExt;



{-------------------------------------------------------------------------------------------------------------
  Returns the control at the specified position (can be used with Mouse.CursorPos)

  This is a better alternative to FindVCLWindow and ControlAtPos because:
    FindVCLWindow doesn't search disabled controls (Enabled=False).
    TWinControl.ControlAtPos doesn't search controls if they are disabled indirectly (for example if Button.Enabled=True, but Button.Parent.Enabled=False).
  Source:
    https://stackoverflow.com/questions/6719620/how-do-i-get-the-control-that-is-under-the-cursor-in-delphi
-------------------------------------------------------------------------------------------------------------}
function FindControlAtPos(ScreenPos: TPoint): TControl;  { Recursive }
VAR
  i: Integer;
  f, m: TForm;
  p: TPoint;
  r: TRect;
begin
  Result := NIL;
  for i := Screen.FormCount-1 downto 0 DO
    begin
      f := Screen.Forms[i];
      if f.Visible
      AND (f.Parent= NIL)
      AND (f.FormStyle <> fsMDIChild)
      AND TRect.Create(f.Left, f.Top, f.Left+f.Width, f.Top+f.Height).Contains(ScreenPos)
      then Result := f;
    end;
  Result := FindSubcontrolAtPos(Result, ScreenPos, ScreenPos);

  if (Result is TForm)
  AND (TForm(Result).ClientHandle<>0) then
   begin
    WinAPI.Windows.GetWindowRect(TForm(Result).ClientHandle, r);
    p := TPoint.Create(ScreenPos.X-r.Left, ScreenPos.Y-r.Top);
    m := NIL;
    for i := TForm(Result).MDIChildCount-1 downto 0 do
     begin
      f := TForm(Result).MDIChildren[i];
      if TRect.Create(f.Left, f.Top, f.Left+f.Width, f.Top+f.Height).Contains(p)
      then m := f;
     end;

    if m <> NIL
    then Result := FindSubcontrolAtPos(m, ScreenPos, p);
   end;
end;


function FindSubcontrolAtPos(Control: TControl; ScreenPos, AClientPos: TPoint): TControl;    { Recursive }
VAR
  i: Integer;
  C: TControl;
begin
  Result := NIL;
  C := Control;
  if (C= nil) OR NOT C.Visible
  OR NOT TRect.Create(C.Left, C.Top, C.Left+C.Width, C.Top+C.Height).Contains(AClientPos) then Exit;

  Result := Control;
  if Control is TWinControl then
    for i := 0 to TWinControl(Control).ControlCount-1 do
    begin
      C := FindSubcontrolAtPos(TWinControl(Control).Controls[i], ScreenPos, Control.ScreenToClient(ScreenPos));
      if C <> NIL
      then Result := C;
    end;
end;








{--------------------------------------------------------------------------------------------------
   VCL
--------------------------------------------------------------------------------------------------}

{ Captures the visual appearance of a TWinControl (TButton, TMemo, TCalendar, etc.) to a bitmap.
  IMPORTANT: The caller is responsible for freeing the returned TBitmap. }
function CopyControl2Bitmap(Control: TWinControl): TBitmap;
begin
 if NOT Assigned(Control)
 then RAISE exception.Create('CopyControl2Bitmap: Control parameter cannot be nil');

 Result:= TBitmap.Create;
 TRY
   Result.SetSize(Control.Width, Control.Height);
   Control.PaintTo(Result.Canvas, 0, 0);
 EXCEPT
   FreeAndNil(Result);
   RAISE;
 END;
end;



procedure CopyClientArea(Control: TWinControl; Target: TBitmap);
VAR DC: HDC;
begin
 if NOT Assigned(Control)
 then RAISE Exception.Create('CopyClientArea: Control parameter cannot be nil');

 RedrawWindow(Control.Handle, NIL, 0, RDW_UPDATENOW OR RDW_ALLCHILDREN);    { What waits for a WM_PAINT is painted first }
 Target.PixelFormat:= pf32bit;
 Target.SetSize(Control.ClientWidth, Control.ClientHeight);
 DC:= GetDCEx(Control.Handle, 0, DCX_CACHE);        { Without DCX_CLIPCHILDREN: the child windows are in the copy }
 if DC = 0
 then RaiseLastOSError;
 TRY
   if NOT BitBlt(Target.Canvas.Handle, 0, 0, Target.Width, Target.Height, DC, 0, 0, SRCCOPY)
   then RaiseLastOSError;
 FINALLY
   ReleaseDC(Control.Handle, DC);
 END;
 GdiFlush;
end;


{ Captures the visual appearance of a TWinControl to a PNG image.
  IMPORTANT: The caller is responsible for freeing the returned TPngImage. }
function CopyControl2Png(Control: TWinControl): TPngImage;
VAR BMP: TBitmap;
begin
 BMP:= CopyControl2Bitmap(Control);  { nil check is performed here }
 TRY
  Result:= TPngImage.Create;
  TRY
    Result.Assign(BMP);
  EXCEPT
    FreeAndNil(Result);
    RAISE;
  END;
 FINALLY
  FreeAndNil(BMP);
 END;
end;




procedure CopyParentImage(Control: TControl; Dest: TCanvas);
begin
  VclUtilsExt.CopyParentImage(Control, Dest);
end;






{ Returns the complete class inheritance hierarchy for the specified control,
  from its actual class type down to TObject. Useful for debugging and understanding control types. }
function ShowInheritanceTree(Control: TControl): string;
var
  ClassRef: TClass;
begin
  if Control = NIL
  then raise Exception.Create('ShowInheritanceTree: Control parameter cannot be nil');

  Result:= '';
  ClassRef := Control.ClassType;

  WHILE ClassRef <> NIL do
   begin
    Result:= Result+ ' '+ ClassRef.ClassName + #13#10;
    ClassRef := ClassRef.ClassParent;
   end;
end;


{ Returns a comma-separated list of all active TControlState flags for debugging purposes. }
function ShowControlState(Control: TControl): string;
begin
 if Control = NIL
 then raise Exception.Create('ShowControlState: Control parameter cannot be nil');

 Result:= 'ControlState: ';
 if csLButtonDown      in Control.ControlState then Result:= Result+ 'csLButtonDown, ';
 if csClicked          in Control.ControlState then Result:= Result+ 'csClicked, ';
 if csPalette          in Control.ControlState then Result:= Result+ 'csPalette, ';
 if csReadingState     in Control.ControlState then Result:= Result+ 'csReadingState, ';
 if csAlignmentNeeded  in Control.ControlState then Result:= Result+ 'csAlignmentNeeded, ';
 if csFocusing         in Control.ControlState then Result:= Result+ 'csFocusing, ';
 if csCreating         in Control.ControlState then Result:= Result+ 'csCreating, ';
 if csPaintCopy        in Control.ControlState then Result:= Result+ 'csPaintCopy, ';
 if csCustomPaint      in Control.ControlState then Result:= Result+ 'csCustomPaint, ';
 if csDestroyingHandle in Control.ControlState then Result:= Result+ 'csDestroyingHandle, ';
 if csDocking          in Control.ControlState then Result:= Result+ 'csDocking, ';
 if csDesignerHide     in Control.ControlState then Result:= Result+ 'csDesignerHide, ';
 if csPanning          in Control.ControlState then Result:= Result+ 'csPanning, ';
 if csRecreating       in Control.ControlState then Result:= Result+ 'csRecreating, ';
 if csAligning         in Control.ControlState then Result:= Result+ 'csAligning, ';
 if csGlassPaint       in Control.ControlState then Result:= Result+ 'csGlassPaint, ';
 if csPrintClient      in Control.ControlState then Result:= Result+ 'csPrintClient, ';
 {$IF Declared(csDPIIsolated)}   // Not in Delphi 11
 if csReadingProps     in Control.ControlState then Result:= Result+ 'csReadingProps, ';
 if csDPIIsolated      in Control.ControlState then Result:= Result+ 'csDPIIsolated, ';
 {$ENDIF}
end;


{ Returns a comma-separated list of all active TComponentState flags for debugging purposes. }
function ShowComponentState(Component: TComponent): string;
begin
 if Component = NIL
 then raise Exception.Create('ShowComponentState: Component parameter cannot be nil');

 Result:= 'ComponentState: ';
 if csLoading          in Component.ComponentState then Result:= Result+ 'csLoading, ';
 if csReading          in Component.ComponentState then Result:= Result+ 'csReading, ';
 if csWriting          in Component.ComponentState then Result:= Result+ 'csWriting, ';
 if csDestroying       in Component.ComponentState then Result:= Result+ 'csDestroying, ';
 if csDesigning        in Component.ComponentState then Result:= Result+ 'csDesigning, ';
 if csAncestor         in Component.ComponentState then Result:= Result+ 'csAncestor, ';
 if csUpdating         in Component.ComponentState then Result:= Result+ 'csUpdating, ';
 if csFixups           in Component.ComponentState then Result:= Result+ 'csFixups, ';
 if csFreeNotification in Component.ComponentState then Result:= Result+ 'csFreeNotification, ';
 if csInline           in Component.ComponentState then Result:= Result+ 'csInline, ';
 if csDesignInstance   in Component.ComponentState then Result:= Result+ 'csDesignInstance, ';
end;


{ Makes the specified control to blink 5 times, to attract user's attention }
procedure BlinkControl(Control: TControl);
begin
 if Control = NIL
 then raise Exception.Create('BlinkControl: Control parameter cannot be nil');

 for VAR i:= 1 to 5 DO
  begin
   Control.Visible:= NOT Odd(i);
   Control.Update;
   Sleep(100);
  end;
 Control.Visible:= TRUE;
end;


{ Align caption of the specified control to left. Example of usage: AlignCaptionToLeft(Button1.Handle)) }
procedure AlignCaptionToLeft(Handle: HWND);
VAR Style: NativeInt;   { GetWindowLongPtr returns LONG_PTR (= NativeInt). A DWORD here truncates on Win64. }
begin
 Style := GetWindowLongPtr(Handle, GWL_STYLE);                { getWindowLong_ was replaced with getWindowLongPtr for 64 bit compatibility. Details: http://docwiki.embarcadero.com/RADStudio/Seattle/en/Converting_32-bit_Delphi_Applications_to_64-bit_Windows }
 SetLastError(0);
 if SetWindowLongptr(Handle, GWL_STYLE, Style OR bs_left)= 0  { setWindowLong_ was replaced with getWindowLongPtr for 64 bit compatibility. Details: http://docwiki.embarcadero.com/RADStudio/Seattle/en/Converting_32-bit_Delphi_Applications_to_64-bit_Windows }
 then
   AppDataCore.LogWarn('AlignCaptionToLeft: cannot change the window style. '+ SysErrorMessage(GetLastError));
end;



{--------------------------------------------------------------------------------------------------
   VCL
--------------------------------------------------------------------------------------------------}

{ The CanFocus VCL function is totally flawed and unreliable. Use this instead.
  https://stackoverflow.com/questions/41016976 }
function CanFocus(Control: TWinControl): Boolean;
begin
 if Control = NIL
 then EXIT(FALSE);

 Result:= Control.CanFocus AND Control.Enabled AND Control.Visible;
 if Result
 AND (Control.Parent <> NIL)
 then
   { Recursive call:
     This control might be hosted by a panel which could be also invisible/disabled. So, we need to check all the parents down the road. We stop at the control that has no parent: the top form.
     A form embedded in another form is only a stop on the way: TWinControl.SetFocus gives the focus to the top form, and TCustomForm.SetFocus raises EInvalidOperation when that one is invisible or disabled.
     Also see: GetParentForm }
   Result:= CanFocus(Control.Parent);
end;


procedure SetFocus(Control: TWinControl);
begin
 if CanFocus(Control)
 then Control.SetFocus;
end;


{ Enable/disable all controls in the specified control }
procedure EnableDisable(Control: TWinControl; Enable: Boolean);
VAR i: Integer;
begin
 if Control = NIL
 then raise Exception.Create('EnableDisable: Control parameter cannot be nil');

 Control.Enabled:= Enable;                               { Disable self }
 for i:= 0 to Control.ControlCount-1 DO
   Control.Controls[i].Enabled:= Enable;                 { Disable children - TControl has Enabled property }
end;


{ Disable and uncheck CheckBox if BasedOn is checked.
  TButtonControl is the base class for a push button, check box, or radio button. }
procedure ToggleCheckbox(CheckBox: TCheckBox; BasedOn: TButtonControl);
VAR Checked: Boolean;
begin
 if CheckBox = NIL
 then raise Exception.Create('ToggleCheckbox: CheckBox parameter cannot be nil');
 if BasedOn = NIL
 then raise Exception.Create('ToggleCheckbox: BasedOn parameter cannot be nil');

 if BasedOn is TCheckBox
 then Checked:= TCheckBox(BasedOn).Checked
 else
   if BasedOn is TRadioButton
   then Checked:= TRadioButton(BasedOn).Checked
   else RAISE Exception.Create('ToggleCheckbox: Unknown control type - '+ BasedOn.Name);

 CheckBox.Enabled:= NOT Checked;
 if NOT CheckBox.Enabled                 { If disabled, also uncheck it }
 then CheckBox.Checked:= FALSE;
end;


{ TSpinEdit and TNumberBox apply MinValue/MaxValue only when they lose the focus (CMExit).
  The Enter key can save the settings while the user is still in the box.
  MinValue = MaxValue means "no limits" (TSpinEdit.CheckValue). }
function ValueInLimits(Spin: TSpinEdit): Integer;
begin
 Result:= Spin.Value;
 if Spin.MinValue <> Spin.MaxValue
 then Result:= System.Math.EnsureRange(Result, Spin.MinValue, Spin.MaxValue);
end;


{ A TNumberBox has no limits only when both limits are 0 (TCustomNumberBox.IsMinMaxActive).
  An emptied box reads as 0. }
function ValueInLimits(Box: TNumberBox): Extended;
begin
 Result:= Box.Value;
 if (Box.MinValue <> 0) OR (Box.MaxValue <> 0)
 then Result:= System.Math.EnsureRange(Result, Box.MinValue, Box.MaxValue);
end;


{ The line height is tmHeight: internal leading included, external leading not (measured on RICHEDIT50W with 9 fonts).
  PointFont: the VCL gives the rich edit the font size in whole points (TCustomRichEdit.WMSetFont, TTextAttributes.Assign), so its lines can be higher than those of Font.Handle
  (measured: Segoe UI, Height -16 at 120 PPI = 10 points: 23 pixels, tmHeight of Font.Handle 21). }
function RichEditLineHeight(Font: TFont): Integer;
VAR
   DC: HDC;
   OldFont: HGDIOBJ;
   PointFont: TFont;
   Metrics: TTextMetric;
begin
 PointFont:= TFont.Create;
 TRY
   PointFont.Assign(Font);
   PointFont.Height:= -MulDiv(Font.Size, Font.PixelsPerInch, 72);

   DC:= GetDC(0);
   TRY
     OldFont:= SelectObject(DC, PointFont.Handle);
     GetTextMetrics(DC, Metrics);
     SelectObject(DC, OldFont);
   FINALLY
     ReleaseDC(0, DC);
   END;
 FINALLY
   FreeAndNil(PointFont);
 END;
 Result:= Metrics.tmHeight;
end;


{ Where the first character of the line stands. EM_POSFROMCHAR counts from the client area, so Y changes when the text is scrolled. }
function lineTop(RichEdit: TRichEdit; Line: Integer): Integer;
VAR Place: TPoint;
begin
 SendMessage(RichEdit.Handle, EM_POSFROMCHAR, WPARAM(@Place), SendMessage(RichEdit.Handle, EM_LINEINDEX, Line, 0));
 Result:= Place.Y;
end;


function RichEditTextHeight(RichEdit: TRichEdit; LastLineHeight: Integer = 0): Integer;
begin
 if LastLineHeight = 0
 then LastLineHeight:= RichEditLineHeight(RichEdit.Font);
 Result:= lineTop(RichEdit, SendMessage(RichEdit.Handle, EM_GETLINECOUNT, 0, 0) - 1) - lineTop(RichEdit, 0) + LastLineHeight;
end;


function RichEditWholeLinesHeight(RichEdit: TRichEdit; LastLineHeight: Integer = 0): Integer;
VAR i, Bottom, Last: Integer;
begin
 if LastLineHeight = 0
 then LastLineHeight:= RichEditLineHeight(RichEdit.Font);
 Result:= RichEdit.ClientHeight;
 Last  := SendMessage(RichEdit.Handle, EM_GETLINECOUNT, 0, 0) - 1;
 for i:= 0 to Last do
  begin                               { A line ends where the next one starts, because lines can differ in height }
   if i = Last
   then Bottom:= lineTop(RichEdit, Last) + LastLineHeight
   else Bottom:= lineTop(RichEdit, i + 1);
   if (i > 0) AND (Bottom > RichEdit.ClientHeight) then EXIT;
   Result:= Bottom;
  end;
end;


{ Positions BottomCtrl directly below TopControl (with 1 pixel overlap for splitters).
  Useful for positioning splitters under their connected controls. }
procedure PushControlDown(BottomCtrl, TopControl: TControl);
begin
 if BottomCtrl = NIL
 then raise Exception.Create('PushControlDown: BottomCtrl parameter cannot be nil');
 if TopControl = NIL
 then raise Exception.Create('PushControlDown: TopControl parameter cannot be nil');

 BottomCtrl.Top:= TopControl.Top+ TopControl.Height- 1;
end;


{ Set the active tab for the specified PageControl, but instead of using an index we use a string }
function SetActivePage(PageControl: TPageControl; CONST PageName: string): TTabSheet;
begin
 if PageControl = NIL
 then raise Exception.Create('SetActivePage: PageControl parameter cannot be nil');

 if PageName = ''
 then raise Exception.Create('SetActivePage: PageName parameter cannot be empty');

 Result:= NIL;
 for VAR i:= 0 to PageControl.PageCount-1 DO
   if SameText(PageControl.Pages[i].Name, PageName)
   AND PageControl.Pages[i].TabVisible then
     begin
      PageControl.ActivePageIndex:= i;
      Result:= PageControl.Pages[i];
      Break;
     end;
end;


{ Force repainting of this control }
procedure RefreshNow(Ctrl: TControl);
begin
  if Ctrl = NIL
  then raise Exception.Create('RefreshNow: Ctrl parameter cannot be nil');

  Ctrl.Refresh;
end;









{--------------------------------------------------------------------------------------------------
   Caption effects
--------------------------------------------------------------------------------------------------}
procedure ScrollAppTitle(DirectionLeft: Boolean);                                        { use it in a timer set it at 250ms }
begin
 if Length(Application.Title) < 2
 then EXIT;

 if DirectionLeft
 then Application.Title:= System.Copy(Application.Title, 2, Length(Application.Title)) + Application.Title[1]   { left direction }
 else Application.Title:= Application.Title[Length(Application.Title)] + System.Copy(Application.Title, 1, Length(Application.Title) - 1);    { right direction }
end;


procedure ScrollFormCaption(Form: TForm);                                                { use it in a timer set it at 250ms }
begin
  if Form = NIL
  then raise Exception.Create('ScrollFormCaption: Form parameter cannot be nil');

  if Length(Form.Caption) < 2
  then EXIT;

  Form.Caption:= System.Copy(Form.Caption, 2, Length(Form.Caption)) + Form.Caption[1];    { left direction }
end;







{--------------------------------------------------------------------------------------------------
   ACTIONS / MENUS
   See also: LightVcl.Common.KeybShortcuts.pas
--------------------------------------------------------------------------------------------------}

{ Returns True if the component (TMenuItem, TButton, etc) has an Action assigned.
  Uses RTTI to check for the Action property. }
function HasAction(Component: TComponent): Boolean;
begin
  Result:= (Component <> NIL)
       AND System.TypInfo.IsPublishedProp(Component, 'Action')
       AND (GetObjectProp(Component, 'Action') <> NIL);
end;


{ Sets both Enabled and Visible properties of an action.
  Disabling the action will also disable any associated menus/buttons. }
procedure ActionVisibility(Item: TAction; Show: Boolean);
begin
 if Item = NIL
 then raise Exception.Create('ActionVisibility: Item parameter cannot be nil');

 Item.Enabled:= Show;
 Item.Visible:= Show;
end;


{ Sets menu item visibility. If the menu has an associated action, the action is modified instead. }
procedure MenuVisibility(Item: TMenuItem; Enabled, Visible: Boolean);
begin
 if Item = NIL
 then raise Exception.Create('MenuVisibility: Item parameter cannot be nil');

 if Item.Action <> NIL                                                   { This menu has action associated? }
 then
   begin
    TAction(Item.Action).Enabled:= Enabled;                              { Disabling the action will also disable the menu }
    TAction(Item.Action).Visible:= Visible;
   end
 else
   begin
    Item.Enabled:= Enabled;
    Item.Visible:= Visible;
   end;
end;


{ Recursively sets visibility for ParentMenu and all its children (submenus). }
procedure SetChildVisibility(ParentMenu: TMenuItem; Enabled, Visible: Boolean);
VAR i: Integer;
begin
 if ParentMenu = NIL
 then raise Exception.Create('SetChildVisibility: ParentMenu parameter cannot be nil');

 MenuVisibility(ParentMenu, Enabled, Visible);
 for i:= 0 to ParentMenu.Count-1 DO
   SetChildVisibility(ParentMenu.Items[i], Enabled, Visible);
end;


procedure SetChildVisibility(ParentMenu: TMenuItem; Visible: Boolean);
begin
 SetChildVisibility(ParentMenu, Visible, Visible);
end;


{ Creates and adds a new submenu item to ParentMenu.
  Returns the created TMenuItem. Caller does NOT need to free it - the owner (ParentMenu) manages its lifetime. }
function AddSubMenu(ParentMenu: TMenuItem; CONST Caption: string; Event: TNotifyEvent): TMenuItem;
begin
   if ParentMenu = NIL
   then raise Exception.Create('AddSubMenu: ParentMenu parameter cannot be nil');

   Result := TMenuItem.Create(ParentMenu);
   TRY
     Result.AutoCheck  := FALSE;
     Result.AutoHotkeys:= maManual;
     Result.OnClick    := Event;
     Result.Caption    := Caption;
     ParentMenu.Add(Result);
   EXCEPT
     FreeAndNil(Result);
     RAISE;
   END;
end;


{ Removes and frees all submenu items from ParentMenu. }
procedure RemoveSubmenus(ParentMenu: TMenuItem);
VAR
   i: Integer;
   SubItem: TMenuItem;
begin
 if ParentMenu = NIL
 then raise Exception.Create('RemoveSubmenus: ParentMenu parameter cannot be nil');

 for i:= ParentMenu.Count-1 downto 0 DO
  begin
    SubItem:= ParentMenu.Items[i];
    ParentMenu.Remove(SubItem);
    FreeAndNil(SubItem);
  end;
end;




{ Creates a control dynamically at runtime.
  Example: CreateControl(TEdit, 'Edit1', Panel1, 10, 10, 100, 20);
  The control is owned by Parent, so it will be automatically freed when Parent is destroyed. }
function CreateControl(ControlClass: TControlClass; const ControlName: string; Parent: TWinControl; X, Y, W, H: Integer): TControl;
begin
  if Parent = NIL
  then raise Exception.Create('CreateControl: Parent parameter cannot be nil');

  Result := ControlClass.Create(Parent);
  TRY
    Result.Parent := Parent;
    Result.Name   := ControlName;      { Raises EComponentError when the name is invalid or Parent already owns a component with this name }
    Result.SetBounds(X, Y, W, H);
    Result.Visible:= True;
  EXCEPT
    FreeAndNil(Result);
    RAISE;
  END;
end;



end.
