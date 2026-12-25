UNIT LightFmx.Common.CenterControl;

{=============================================================================================================
   2026.12.25
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Functions for centering and positioning controls and forms in FMX.

   Includes:
     - Form positioning (within primary screen or parent form)
     - Control positioning (within parent bounds)
     - Size of the panel beside a splitter

   Note: FMX uses Single (floating-point) for coordinates, unlike VCL's Integer.
=============================================================================================================}

INTERFACE

USES
  System.Math,
  System.Types,
  FMX.Controls,
  FMX.StdCtrls,
  FMX.Forms,
  FMX.Types,
  FMX.Platform;


procedure CenterFormOnDesktop(Form: TForm);

// Ensures the given form remains entirely within the visible work area of the primary monitor.
procedure EnsureFormVisibleOnScreen(Form: TForm);

// TRUE when the form's rectangle overlaps at least one connected display's work area.
function FormIsOnSomeDisplay(Form: TForm): Boolean;

// Centers a child form relative to a parent form's current position and size. Ideal for dialog-style forms: it calculates offsets based on the parent form's absolute Position and dimensions.
procedure CenterFormOnParent(Form: TForm; AParent: TForm);

// Centers a control within its immediate parent. Asserts if the control has no parent.
procedure CenterControl(Ctrl: TControl); overload;

// Centers a control within a rectangle of given dimensions.
procedure CenterControl(Ctrl: TControl; const AParentWidth, AParentHeight: Single); overload;

// Adjusts a control's Position so that it remains fully visible within its parent container.
procedure EnsureControlVisible(Ctrl: TControl); overload;

// Clamps a control's position ensuring the control never extends outside the given rectangle.
procedure EnsureControlVisible(Ctrl: TControl; const AParentWidth, AParentHeight: Single); overload;

// Size of the panel that the splitter resizes: its width for a splitter aligned Left or Right, its height for Top or Bottom. 0 = no panel.
function  GetSplitterPanelSize(Splitter: TSplitter): Single;

// Resizes the panel beside the splitter. The outer edge of the panel stays where it is, and FMX puts the splitter beside the panel.
procedure SetSplitterPanelSize(Splitter: TSplitter; NewSize: Single);


IMPLEMENTATION


{ Centers the given form on the primary screen, so that the form appears in the exact center of the desktop.
  Requires IFMXScreenService to be available. }
procedure CenterFormOnDesktop(Form: TForm);
var
  ScreenSvc: IFMXScreenService;
  ScreenSize: TPointF;
begin
  Assert(Assigned(Form), 'CenterFormOnDesktop: Form parameter cannot be nil');

  if TPlatformServices.Current.SupportsPlatformService(IFMXScreenService, IInterface(ScreenSvc)) then
  begin
    ScreenSize:= ScreenSvc.GetScreenSize;
    Form.Left:= Round((ScreenSize.X - Form.Width)  / 2);
    Form.Top := Round((ScreenSize.Y - Form.Height) / 2);
  end;
end;



{ Ensures the given form remains entirely within the visible work area of the PRIMARY monitor.
  Screen.WorkAreaRect is the primary display's usable area, excluding the taskbar — on Windows it
  resolves to SystemParametersInfo(SPI_GETWORKAREA) (FMX.Platform.Screen.Win.pas). It is therefore
  NOT the whole virtual desktop: calling this unconditionally on a multi-monitor machine would drag
  a form off the secondary monitor back onto the primary one. Gate it with FormIsOnSomeDisplay. }
procedure EnsureFormVisibleOnScreen(Form: TForm);
var
  WorkArea: TRectF;
  MaxLeft, MaxTop: Single;
begin
  Assert(Assigned(Form), 'EnsureFormVisibleOnScreen: Form parameter cannot be nil');

  WorkArea:= Screen.WorkAreaRect;

  { The form is not shrunk. A form wider or taller than the work area goes to its left or top edge. }
  MaxLeft:= Max(WorkArea.Left, WorkArea.Right  - Form.Width);
  MaxTop := Max(WorkArea.Top,  WorkArea.Bottom - Form.Height);
  Form.Left:= Round(EnsureRange(Form.Left, WorkArea.Left, MaxLeft));
  Form.Top := Round(EnsureRange(Form.Top,  WorkArea.Top,  MaxTop));
end;


{ TRUE when the form overlaps the work area of at least one connected display.

  The case this exists for: a form whose position was saved while a second monitor was attached,
  restored after that monitor is gone. The saved Left lands beyond the remaining desktop, the
  window is created off-screen, and the user sees a running process with no visible window —
  indistinguishable from a hang.

  Overlap, not containment: a form the user deliberately parked half off the right edge is still
  reachable and must not be moved. Only a form with NO intersection anywhere is unreachable. }
function FormIsOnSomeDisplay(Form: TForm): Boolean;
var
  i:        Integer;
  FormRect: TRectF;
begin
  Assert(Assigned(Form), 'FormIsOnSomeDisplay: Form parameter cannot be nil');

  FormRect := TRectF.Create(Form.Left, Form.Top, Form.Left + Form.Width, Form.Top + Form.Height);

  for i := 0 to Screen.DisplayCount - 1 do
    if Screen.Displays[i].WorkArea.IntersectsWith(FormRect) then Exit(TRUE);

  // DisplayCount of 0 means the display service is unavailable (headless / mobile). Nothing
  // useful to compare against, so claim the form is fine and leave its position untouched.
  Result := Screen.DisplayCount = 0;
end;


{ Centers a child form relative to a parent form's current position and size.
  Ideal for dialog-style forms: calculates offsets based on the parent form's absolute position. }
procedure CenterFormOnParent(Form: TForm; AParent: TForm);
begin
  Assert(Assigned(Form), 'CenterFormOnParent: Form parameter cannot be nil');
  Assert(Assigned(AParent), 'CenterFormOnParent: AParent parameter cannot be nil');

  Form.Left:= Round(AParent.Left + (AParent.Width  - Form.Width)  / 2);
  Form.Top := Round(AParent.Top  + (AParent.Height - Form.Height) / 2);
end;


{ Centers a control within its immediate parent.
  The control must have a parent assigned (asserts if not). }
procedure CenterControl(Ctrl: TControl);
var
  ParentControl: TControl;
begin
  Assert(Assigned(Ctrl), 'CenterControl: Ctrl parameter cannot be nil');
  Assert(Assigned(Ctrl.Parent), 'CenterControl: Control has no parent');
  Assert(Ctrl.Parent is TControl, 'CenterControl: Parent must be a TControl descendant');

  ParentControl:= TControl(Ctrl.Parent);
  CenterControl(Ctrl, ParentControl.Width, ParentControl.Height);
end;


{ Centers a control within a rectangle of given dimensions.
  If the control is larger than the given dimensions, the position may become negative. }
procedure CenterControl(Ctrl: TControl; const AParentWidth, AParentHeight: Single);
begin
  Assert(Assigned(Ctrl), 'CenterControl: Ctrl parameter cannot be nil');

  Ctrl.Position.X:= (AParentWidth  - Ctrl.Width) / 2;
  Ctrl.Position.Y:= (AParentHeight - Ctrl.Height) / 2;
end;



{ Adjusts a control's position so that it remains fully visible within its parent container.
  The control must have a parent assigned (asserts if not). }
procedure EnsureControlVisible(Ctrl: TControl);
begin
  Assert(Assigned(Ctrl), 'EnsureControlVisible: Ctrl parameter cannot be nil');
  Assert(Assigned(Ctrl.Parent), 'EnsureControlVisible: Control has no parent');
  Assert(Ctrl.Parent is TControl, 'EnsureControlVisible: Parent must be a TControl descendant');

  EnsureControlVisible(Ctrl, TControl(Ctrl.Parent).Width, TControl(Ctrl.Parent).Height);
end;



{ Clamps a control's position ensuring the control never extends outside the given rectangle.
  Note: If the control is larger than the parent dimensions, position will be clamped to 0. }
procedure EnsureControlVisible(Ctrl: TControl; const AParentWidth, AParentHeight: Single);
begin
  Assert(Assigned(Ctrl), 'EnsureControlVisible: Ctrl parameter cannot be nil');

  Ctrl.Position.X:= EnsureRange(Ctrl.Position.X, 0, Max(0, AParentWidth  - Ctrl.Width));
  Ctrl.Position.Y:= EnsureRange(Ctrl.Position.Y, 0, Max(0, AParentHeight - Ctrl.Height));
end;


{-------------------------------------------------------------------------------------------------------------
   SPLITTER
   Only the aligns Left, Right, Top and Bottom are supported.
   The VCL twin: LightVcl.Common.CenterControl.pas.
-------------------------------------------------------------------------------------------------------------}

{ The edge by which FMX sorts the controls with the same Align (InsertBefore in AlignObjects, FMX.Types.pas). A control further outside has a smaller value. }
function outerEdge(Ctrl: TControl): Single;
begin
  case Ctrl.Align of
    TAlignLayout.Left  : Result:= Ctrl.Position.X;
    TAlignLayout.Top   : Result:= Ctrl.Position.Y;
    TAlignLayout.Right : Result:= -(Ctrl.Position.X + Ctrl.Width);
    TAlignLayout.Bottom: Result:= -(Ctrl.Position.Y + Ctrl.Height);
  else
    Result:= 0;
  end;
end;


{ The panel that the user resizes with this splitter, or NIL: the nearest control outside the splitter, with the same Align.
  Not the control under a point beside the splitter, as in TSplitter.FindObject (FMX.StdCtrls.pas): while a form loads, FMX aligns nothing, and a panel that has just grown lies over its neighbours.
  A hidden splitter finds its hidden panel. }
function findSplitterPanel(Splitter: TSplitter): TControl;
VAR
  i: Integer;
  Ctrl: TControl;
begin
  Result:= NIL;
  if (Splitter.Parent = NIL)
  OR NOT (Splitter.Align in [TAlignLayout.Left, TAlignLayout.Right, TAlignLayout.Top, TAlignLayout.Bottom]) then EXIT;

  for i:= 0 to Splitter.Parent.ChildrenCount - 1 do
    if (Splitter.Parent.Children[i] is TControl)
    AND (Splitter.Parent.Children[i] <> Splitter) then
      begin
        Ctrl:= TControl(Splitter.Parent.Children[i]);
        if (Ctrl.Align = Splitter.Align)
        AND (Ctrl.Visible = Splitter.Visible)
        AND (outerEdge(Ctrl) <= outerEdge(Splitter))                       { Equal: a panel dragged shut }
        AND ((Result = NIL) OR (outerEdge(Ctrl) > outerEdge(Result)))
        then Result:= Ctrl;
      end;
end;


function GetSplitterPanelSize(Splitter: TSplitter): Single;
VAR Panel: TControl;
begin
  Panel:= findSplitterPanel(Splitter);
  if Panel = NIL then EXIT(0);

  if Splitter.Align in [TAlignLayout.Left, TAlignLayout.Right]
  then Result:= Panel.Width
  else Result:= Panel.Height;
end;


{ Right and Bottom need SetBounds: FMX aligns after every single change of position or size, and between two changes the panel could jump over a neighbour.
  The size is not limited to the parent: while a form loads, its window and its panels still have their design size. }
procedure SetSplitterPanelSize(Splitter: TSplitter; NewSize: Single);
VAR Panel: TControl;
begin
  Panel:= findSplitterPanel(Splitter);
  if Panel = NIL then EXIT;

  case Splitter.Align of
    TAlignLayout.Left  : Panel.Width := NewSize;
    TAlignLayout.Top   : Panel.Height:= NewSize;
    TAlignLayout.Right : Panel.SetBounds(Panel.Position.X + Panel.Width - NewSize, Panel.Position.Y, NewSize, Panel.Height);
    TAlignLayout.Bottom: Panel.SetBounds(Panel.Position.X, Panel.Position.Y + Panel.Height - NewSize, Panel.Width, NewSize);
  end;
end;


end.
