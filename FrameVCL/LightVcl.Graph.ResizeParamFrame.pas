UNIT LightVcl.Graph.ResizeParamFrame;      //todo 2: rename this to LightVcl.Graph.ResizeParamEditor

{=============================================================================================================
   2026.01.30
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

   GUI frame where the user can edit the parameters of the resizing algorithm (LightVcl.Graph.Resize.pas).
   Works on a RResizeParams record (LightCore.Graph.ResizeParams.pas).

   !!! Don't add dependencies to LightVisControls.dpk because that package is compiled after this one !!!

   How to make a quick program that resizes an image:

      procedure btnResizeClick(Sender: TObject);
      VAR
         Params: RResizeParams;
      begin
       Params.Reset;                            // MANDATORY for local records: ObjectFromGUI fills ONLY the GUI-edited fields - FitTolerance/ResizePanoram would stay uninitialized stack garbage
       ResizeParamsFrame.ObjectFromGUI(@Params);
       Params.MaxWidth := Monitor.Width;
       Params.MaxHeight:= Monitor.Height;

       VAR BMP:= LoadAndStretch(FileName, Params);
       if BMP <> NIL
       then Bmp2Jpg(BMP, LightCore.IO.IncrementFileName(FileName), 95);
      end;

-------------------------------------------------------------------------------------------------------------
   TESTER:
       c:\Projects\LightSaber ImageResampler Test\ResamplerTester.dpr
-------------------------------------------------------------------------------------------------------------}

INTERFACE

USES
  System.Classes, System.SysUtils,
  Vcl.Controls, Vcl.Forms, Vcl.StdCtrls, Vcl.NumberBox, Vcl.Samples.Spin,
  LightCore.Graph.ResizeParams;

TYPE
  TResizeParameters = class(TFrame)
    numForceHeight : TNumberBox;
    numForceWidth  : TNumberBox;
    radForceHeight : TRadioButton;
    radForceWidth  : TRadioButton;
    radStretch     : TRadioButton;
    radZoomAuto    : TRadioButton;
    radZoomCustom  : TRadioButton;
    radZoomFill    : TRadioButton;
    radZoomFit     : TRadioButton;
    radZoomNone    : TRadioButton;
    spnZoomCustom  : TNumberBox;
    spnZoomMax     : TSpinEdit;
    chkZoomMax     : TCheckBox;               // we can add published properties in order to use them in the Object Inspector later.
    lblZoomMaxPct  : TLabel;                  // The "%" after spnZoomMax. Enabled together with chkZoomMax and spnZoomMax.
    procedure GUIChanged (Sender: TObject);
  public
    procedure GUIFromObject(ResizeParams: PResizeParams);  { Set the GUI according to the values stored in the ResizeParams record }
    procedure ObjectFromGUI(ResizeParams: PResizeParams);  { Load values from the GUI into the ResizeParams record }
  published
  end;


procedure Register;

IMPLEMENTATION {$R *.dfm}

USES
  System.Math;



{ Reads values from GUI controls into the ResizeParams record.
  Note: If no radio button is checked (unexpected state), ResizeOpp defaults to roAutoDetect. }
procedure TResizeParameters.ObjectFromGUI(ResizeParams: PResizeParams);
begin
  Assert(ResizeParams <> NIL, 'ObjectFromGUI: ResizeParams cannot be nil');

  { Determine resize operation from radio buttons }
  if radZoomNone.Checked
  then ResizeParams.ResizeOpp:= roNone else
  if radZoomAuto.Checked
  then ResizeParams.ResizeOpp:= roAutoDetect else
  if radZoomFit.Checked
  then ResizeParams.ResizeOpp:= roFit else
  if radZoomFill.Checked
  then ResizeParams.ResizeOpp:= roFill else
  if radZoomCustom.Checked
  then ResizeParams.ResizeOpp:= roCustom else
  if radForceWidth.Checked
  then ResizeParams.ResizeOpp:= roForceWidth else
  if radForceHeight.Checked
  then ResizeParams.ResizeOpp:= roForceHeight else
  if radStretch.Checked
  then ResizeParams.ResizeOpp:= roStretch
  else RAISE Exception.Create('TResizeParameters - Unknown GUI parameter!');             { here was a fefault fallback introduced by you! this prevented us to find the bug easily never do this. raise instead }

  ResizeParams.MaxZoomUse  := chkZoomMax.Checked;

  { These controls apply MinValue/MaxValue only when they lose the focus (TSpinEdit.CMExit, TCustomNumberBox.CMExit).
    The Enter key can save the settings while the user is still in the box, and an emptied TNumberBox reads as 0. }
  ResizeParams.MaxZoomVal  := EnsureRange(spnZoomMax.Value, spnZoomMax.MinValue, spnZoomMax.MaxValue);
  ResizeParams.ForcedWidth := Round(EnsureRange(numForceWidth.Value,  numForceWidth.MinValue,  numForceWidth.MaxValue));
  ResizeParams.ForcedHeight:= Round(EnsureRange(numForceHeight.Value, numForceHeight.MinValue, numForceHeight.MaxValue));
  ResizeParams.CustomZoom  := EnsureRange(spnZoomCustom.Value, spnZoomCustom.MinValue, spnZoomCustom.MaxValue);
end;


{ Sets GUI controls according to the values stored in the ResizeParams record.
  Warning: Double-buffering on the parent form can cause visual glitches with skins active. }
procedure TResizeParameters.GuiFromObject(ResizeParams: PResizeParams);
begin
  Assert(ResizeParams <> NIL, 'GUIFromObject: ResizeParams cannot be nil');

  { Warning about double-buffering - only check if parented }
  //Assert((Parent = NIL) OR NOT Parent.DoubleBuffered, 'TResizeParameters frame may have visual issues when its parent is double-buffered and skins are active');

  case ResizeParams.ResizeOpp of
    roNone       : radZoomNone.Checked   := TRUE;
    roAutoDetect : radZoomAuto.Checked   := TRUE;
    roFit        : radZoomFit.Checked    := TRUE;
    roFill       : radZoomFill.Checked   := TRUE;
    roCustom     : radZoomCustom.Checked := TRUE;
    roForceWidth : radForceWidth.Checked := TRUE;
    roForceHeight: radForceHeight.Checked:= TRUE;
    roStretch    : radStretch.Checked    := TRUE;
    else raise Exception.Create('TResizeParameters - Unknown GUI parameter!!!');
  end;

  chkZoomMax.Checked     := ResizeParams.MaxZoomUse;
  spnZoomMax.Value       := ResizeParams.MaxZoomVal;
  numForceWidth.ValueInt := ResizeParams.ForcedWidth;
  numForceHeight.ValueInt:= ResizeParams.ForcedHeight;
  spnZoomCustom.Value    := ResizeParams.CustomZoom;
end;








procedure TResizeParameters.GUIChanged(Sender: TObject);
begin
 chkZoomMax.Enabled:= radZoomAuto.Checked;
 spnZoomMax.Enabled:= radZoomAuto.Checked;
 lblZoomMaxPct.Enabled:= radZoomAuto.Checked;
end;


procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TResizeParameters]); //register the frame in the desired component category
end;


end.
