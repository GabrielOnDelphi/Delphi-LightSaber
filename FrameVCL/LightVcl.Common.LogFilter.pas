UNIT LightVcl.Common.LogFilter;

// NEW LOG based on TStringGrid

{=============================================================================================================
   2026.05.06
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

==============================================================================================================
   For the new log (the one based on TStringGrid)
     Min= ?,      lvVerbose
     Max= ?       lvErrors

   Tester:
     c:\Projects\LightSaber\Demo\Demo LightLog\Demo_Log.dpr
=============================================================================================================}

INTERFACE

USES
   System.SysUtils, System.Classes, Vcl.Controls, Vcl.ExtCtrls, Vcl.ComCtrls, Vcl.StdCtrls,
   LightVcl.Common.LogViewer, LightCore.LogTypes;

TYPE
  TLogVerbFilter = class(TPanel)
   private
     FLog          : TLogViewer;
     VerboLabel    : TLabel;
     FTrackBar     : TTrackBar;
     FShowDebugMsg : Boolean;

     function  getVerbosity: TLogVerbLvl;            //Note: The "master" of the verbosity events is the Grid not the trackbar
     procedure setVerbosity   (Value: TLogVerbLvl);
     procedure setLog         (Value: TLogViewer);
     procedure setShowDebugMsg(Value: Boolean);
     procedure updateLabel;
   protected
     procedure Loaded; override;
     procedure Notification(AComponent: TComponent; Operation: TOperation); override;
   public
     constructor Create(AOwner: TComponent); override;
     procedure TrackBarChange(Sender: TObject);
  published
     property ShowDebugMsg  : Boolean       read FShowDebugMsg  write setShowDebugMsg default FALSE; { Allow the user to access the lowest (Debug) level }
     property TrackBar      : TTrackBar     read FTrackBar      write FTrackBar;
     property Verbosity     : TLogVerbLvl   read getVerbosity   write setVerbosity;      //Note: The "master" of the verbosity events is the Grid not the trackbar
     property Log           : TLogViewer    read FLog           write setLog;
     { The constructor sets these. Their default must match it, else a value equal to the ancestor's default is not written to the DFM }
     property BevelOuter default bvNone;
     property ShowCaption default FALSE;
     property AlignWithMargins default TRUE;
  end;

procedure Register;

IMPLEMENTATION




constructor TLogVerbFilter.Create(AOwner: TComponent);
begin
 inherited Create(AOwner);             { Note: Don't set 'Parent:= Owner' in constructor. Details: http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create }
 FShowDebugMsg:= False;

 { Set the size here, not in CreateWnd: a SetBounds in CreateWnd realigns the parent with this control first,
   and DoAlign (Vcl.Controls.pas) gives the control that triggered the realign the outermost alRight slot.
   That pushed btnClear of TfrmRamLog under the checkboxes.
   The other defaults go here too: CreateWnd runs after the DFM is read, so it would overwrite the values set in the Object Inspector
   (TWinControl.UpdateShowing creates no window while csReadingState is set). None of these setters needs a window. }
 Width := 260;
 Height:= 27;
 BevelOuter:= bvNone;
 AlignWithMargins:= True;
 ShowCaption := FALSE;                 { https://stackoverflow.com/questions/56859524/how-to-initialize-a-custom-control/64974040?noredirect=1#comment114931111_64974040 }

 VerboLabel:= TLabel.Create(Self);    { Freed by: Owner }
 VerboLabel.Parent:= Self;             { Here we can set the parent }
 VerboLabel.Layout   := tlCenter;
 VerboLabel.Align    := alLeft;
 VerboLabel.Alignment:= taCenter;
 VerboLabel.Hint     := 'Log verbosity' +#13#10+ '(Hide all messages below this level.)';
 VerboLabel.Caption  := 'Verbosity: '+ Verbosity2String(DefaultVerbosity);

 TrackBar:= TTrackBar.Create(Self);
 TrackBar.SetSubComponent(True);
 TrackBar.Parent:= Self;
 TrackBar.Min        := 1;                                      { FShowDebugMsg is FALSE here. setShowDebugMsg changes Min }
 TrackBar.Max        := Integer(High(TLogVerbLvl));           { About enumerations: http://www.delphipages.com/forum/showthread.php?t=58129 }
 TrackBar.Position   := Ord(DefaultVerbosity);                { I need this to synchroniz Log's and track's verbosity. Cannot be moved to CreateWnd if I use LoadForm() }
 TrackBar.Hint       := 'Hide all messages below this level';
 TrackBar.Align      := alRight;
 TrackBar.Name       := 'VerbosityTrackbar';                  { This control MUST have a name so I can save it to INI file }
 TrackBar.Width      := 120;
 TrackBar.OnChange   := TrackBarChange;                       { Last: the Min, Max and Position writes above must not fire it }
end;




procedure TLogVerbFilter.TrackBarChange(Sender: TObject);
begin
 { Skip during DFM loading - trackbar value may change before Log is assigned. }
 if csLoading in ComponentState then EXIT;

 { The label follows the trackbar also when no Log is wired yet }
 updateLabel;

 { Silent EXIT if Log is not yet wired. Showing a modal dialog from a trackbar
   change handler is intrusive — and the trackbar may legitimately fire before the host code calls SetLog (e.g., during early form construction). }
 if Log = NIL then EXIT;

 Log.Verbosity:= Verbosity;
 Log.Populate;
end;


procedure TLogVerbFilter.updateLabel;
begin
 VerboLabel.Caption:= 'Verbosity: '+ Verbosity2String(Verbosity);
end;


{ TrackBarChange exits while the DFM is read, so the label still shows the level set by the constructor.
  Verbosity, TrackBar.Position and Log (setLog takes over the level of the Log) can all have moved the trackbar in the meantime. }
procedure TLogVerbFilter.Loaded;
begin
 inherited Loaded;
 updateLabel;
end;






{ Returns the position of the trackbar as TLogVerbLvl (instead of integer) }
function TLogVerbFilter.getVerbosity: TLogVerbLvl;
begin
  Result:= TLogVerbLvl(TrackBar.Position);
end;


procedure TLogVerbFilter.setVerbosity(Value: TLogVerbLvl);
begin
  TrackBar.Position:= Ord(Value);
end;


procedure TLogVerbFilter.setLog(Value: TLogViewer);
begin
  FLog:= Value;
  if FLog <> NIL then
    begin
      FLog.FreeNotification(Self);    { For a Log that has another owner. See Notification }
      Verbosity:= FLog.Verbosity;
      FLog.RegisterVerbFilter(Self);  { Let the Log know that its verbosity is controlled by this TrackBar }
    end;
end;


{ The Log can be freed before the filter, for example when the programmer deletes it in the form designer }
procedure TLogVerbFilter.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove)
  AND (AComponent = FLog)
  then FLog:= NIL;
end;


procedure TLogVerbFilter.setShowDebugMsg(Value: Boolean);
begin
  FShowDebugMsg := Value;

  if FShowDebugMsg
  then TrackBar.Min:= 0
  else TrackBar.Min:= 1;
end;







procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TLogVerbFilter]);
end;


end.
