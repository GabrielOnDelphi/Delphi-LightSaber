UNIT LightVcl.Visual.MsgDispatcher;

{=============================================================================================================
   2026.01
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------

  A notification bar: shows queued messages one by one, each for a time based on its word count,
  with optional sound, a Mute and a Close button.

  See: What's the difference between CreateWnd and CreateWindowHandle?
  https://stackoverflow.com/questions/582903/whats-the-difference-between-createwnd-and-createwindowhandle
=============================================================================================================}

INTERFACE

USES
   System.SysUtils, System.Classes, Vcl.Controls, Vcl.ExtCtrls, Vcl.StdCtrls, Vcl.Graphics,
   LightVcl.Visual.GradientPanel,
   AniImg;

TYPE
 TOnClose = procedure(Sender: TObject) of object;

 TMsgDispatcher = class(TPanel)
   private
     FAnimate   : TAnimateImage;
     FCloseBtn  : TButton;
     FGradient  : TGradPanel;
     FMainText  : TLabel;
     FMessages  : TStringList;
     FMuteBtn   : TButton;
     FRightPanel: TPanel;
     FSound     : string;
     FTime      : Integer;
     FMute      : Boolean;
     FTimer     : TTimer;
     procedure setTime(Value: Integer);
   protected
     FOnClose: TOnClose;
     procedure TimerTimer  (Sender: TObject);
     procedure ClickExecute(Sender: TObject);
     procedure CloseExecute(Sender: TObject);
     procedure MuteExecute (Sender: TObject);
     procedure PlayTopMsg;                                                                         { When there are no Winapi.Messages, I stop the timer }
     procedure StartAnimation;
   public
     constructor Create(AOwner: TComponent); override;
     destructor  Destroy;                    override;
     procedure AddMessage(sMsg: string);
     procedure ClearMessages;                                                                      { Clear all existing messages }
     procedure AddBlank;
     procedure SetTimerNextRow;                                                                    { Set time out based on the number of words in the next string that I have to display }
     procedure SetImageList(Value: TImageList);
   published
     property dSoundFile  : string   read FSound   write FSound;
     property dTimePerWord: Integer  read FTime    write setTime default 320;                      { How fast can the text disappear from screen (milliseconds per word) }

     property Mute        : Boolean  read FMute    write FMute default FALSE;                      { Mute sound notifications }
     property OnClose     : TOnClose read FOnClose Write FOnClose;                                 { The user pushed the little Close button and the control is not visible on screen anymore }

     { The constructor sets these. Their default must match it, else a value equal to the ancestor's default is not written to the DFM.
       Anchors needs "stored TRUE": the inherited IsAnchorsStored skips [akLeft, akTop] for alNone, and the constructor would win again }
     property Anchors stored TRUE default [akLeft, akTop, akRight, akBottom];
     property BevelInner default bvLowered;
     property ShowCaption default FALSE;
 end;


procedure Register;

IMPLEMENTATION
USES LightCore.Sound, LightCore, LightVcl.Common.Dialogs;
{$WARN GARBAGE OFF}                                                                                {Silence the: 'W1011 Text after final END' warning }
{.$D-}



{--------------------------------------------------------------------------------------------------
   CREATE/DESTROY
--------------------------------------------------------------------------------------------------}
constructor TMsgDispatcher.Create(AOwner: TComponent);
begin
 inherited Create(AOwner);    // Note: Don't set 'Parent:= Owner' in constructor. Details: http://stackoverflow.com/questions/6403217/how-to-set-a-tcustomcontrols-parent-in-create

 { The defaults go here, not in CreateWnd: CreateWnd runs after the DFM is read, so it would overwrite the values set in the Object Inspector
   (TWinControl.UpdateShowing creates no window while csReadingState is set). None of these setters needs a window.
   A size set here, before the control has a parent, is scaled to the parent's PPI by TControl.SetParent, together with the child controls. }
 Width  := 544;
 Height := 46;
 Anchors:= [akLeft, akTop, akRight, akBottom];
 BevelInner := bvLowered;
 //Caption:= '';
 ShowCaption := FALSE; // https://stackoverflow.com/questions/56859524/how-to-initialize-a-custom-control/64974040?noredirect=1#comment114931111_64974040

 { Animated image }
 FAnimate:= TAnimateImage.Create(Self);                                                            { It will be freed by the Parent control }
 FAnimate.Parent:= Self;   //But I can set Parent for child controls
 //FAnimate.SetSubComponent(True);
 FAnimate.Width      := 40;                                                                        { No AutoSize line: it is protected in TAnimateImage, and FALSE by default (TControl) }
 FAnimate.Align      := alLeft;
 FAnimate.Center     := TRUE;
 FAnimate.Active     := FALSE;
 FAnimate.Transparent:= TRUE;
 FAnimate.NumLoops   := 1;                                                                         { Set to loop only once }
 FAnimate.Interval   := 50;

 { Gradient }
 FGradient:= TGradPanel.Create(Self);                                                               { It will be freed by the Parent control }
 FGradient.Parent:= Self;    //But I can set Parent for child controls
 FGradient.Align  := alClient;
 FGradient.Color1 := 16762056;
 FGradient.Color2 := 15657160;
 //FGradient.Style:= gsDiagonalRF;

 { lblMainText }
 FMainText:= TLabel.Create(Self);                                                                  { It will be freed by the Parent control }
 FMainText.Parent:= FGradient;    { Not Self: a TLabel has no window, so Self would paint it under FGradient, which covers the same area }
 FMainText.Align      := alClient;
 FMainText.Caption    := 'Welcome';   { A caption needs no window: without one, WM_SETTEXT only stores the text (TWinControl.DefaultHandler passes it to TControl.DefaultHandler) }
 FMainText.Font.Color := clBlack;
 FMainText.Font.Style := [fsBold];
 FMainText.Font.Size  := 11;
 FMainText.ParentFont := FALSE;
 FMainText.Transparent:= TRUE;
 FMainText.WordWrap   := TRUE;
 FMainText.Layout     := tlCenter;
 FMainText.OnClick    := ClickExecute;

 { Panel - Close/Mute holder }
 FRightPanel:= TPanel.Create(Self);                                                                { It will be freed by the Parent control }
 FRightPanel.Parent:= Self;    //But I can set Parent for child controls
 FRightPanel.Align  := alRight;
 FRightPanel.Caption:= '';
 FRightPanel.Width  := 22;

 { Close button }
 FCloseBtn:= TButton.Create(Self);                                                                 { It will be freed by the Parent control }
 FCloseBtn.Parent:= FRightPanel;
 FCloseBtn.Top        := 2;
 FCloseBtn.Left       := 2;
 FCloseBtn.Width      := 18;
 FCloseBtn.Height     := 18;
 FCloseBtn.Caption    := 'X';
 FCloseBtn.Hint       := 'Close';
 FCloseBtn.ShowHint   := TRUE;
 FCloseBtn.ParentFont := FALSE;
 FCloseBtn.OnClick    := CloseExecute;

 { Mute button }
 FMuteBtn:= TButton.Create(Self);                                                                  { It will be freed by the Parent control }
 FMuteBtn.Parent:= FRightPanel;
 FMuteBtn.Top        := FCloseBtn.Top+ FCloseBtn.Height+ 3;
 FMuteBtn.Left       := 2;
 FMuteBtn.Width      := 18;
 FMuteBtn.Height     := 18;
 FMuteBtn.Caption    := 'M';
 FMuteBtn.Hint       := 'Mute'+CRLFw+ 'Toggle sound on/off';
 FMuteBtn.ShowHint   := TRUE;
 FMuteBtn.ParentFont := FALSE;
 FMuteBtn.OnClick    := MuteExecute;

 FMute:= FALSE;
 FMessages:= TStringList.Create;
 FTimer:= TTimer.Create(NIL);
 FTimer.OnTimer:= TimerTimer;
 FTime:= 320;  {ms}

 { Show the first message which explains what is this control }
 //FMainText.Font.Size:= 11;
 AddMessage('TUTORIAL PANEL - Hints and tutorial messages will be displayed here.');
end;


destructor TMsgDispatcher.Destroy;
begin
 Assert(FTimer <> NIL, 'Timer is NIL.');  // This should not happen
 FreeAndNil(FTimer);
 FreeAndNil(FMessages);
 // Note: StopAnimation causes AV when closing Delphi IDE, so it was removed

 inherited Destroy;
end;



procedure TMsgDispatcher.CloseExecute(Sender: TObject);
begin
 Visible:= FALSE;
 if Assigned(FOnClose)
 then FOnClose(Self);
end;





{--------------------------------------------------------------------------------------------------
   ADD MESSAGE
--------------------------------------------------------------------------------------------------}
procedure TMsgDispatcher.AddMessage(sMsg: string);
begin
 FMessages.Add(sMsg);
 if NOT FTimer.Enabled                                                                             { If the list of messages is empty... }
 then PlayTopMsg;                                                                                  { Display the message right now }
end;


procedure TMsgDispatcher.ClearMessages;                                                            { Clear all existing messages }
begin
 FMessages.Clear;
 FTimer.Enabled:= FALSE;
end;



procedure TMsgDispatcher.AddBlank;
begin
 if Visible then
  begin
    FMessages.Add(' ');
    if NOT FTimer.Enabled                                                                          { If the list of messages is empty... }
    then PlayTopMsg;                                                                               { Display the message right now }
  end;
end;






 

{--------------------------------------------------------------------------------------------------
   TIMER
--------------------------------------------------------------------------------------------------}
procedure TMsgDispatcher.SetTimerNextRow;                                                          { Set time out based on the number of words in the next string that I have to display }
CONST ctSlackTime= 1500;
begin
 FTimer.Enabled:= FMessages.Count> 0;

 if FTimer.Enabled
 then
   if FMessages[0]= ' '                                                                            { Blank the Tutorial }
   then FTimer.Interval:= 3500
   else FTimer.Interval:= dTimePerWord* WordCount(FMessages[0])+ ctSlackTime;
end;



procedure TMsgDispatcher.PlayTopMsg;                                                               { Play message 0 right now. If there are no messages, stop the timer; else prepare the timer to trigger after x seconds }
begin
 if FMessages.Count> 0 then
  begin
    { Show next message }
    FMainText.Caption:= FMessages[0];

    if Visible AND (FMessages[0]<> ' '  ) then
     begin
      { Play GIF & sound }
      if (FAnimate.Images <> NIL) then StartAnimation;
      if (FileExists(dSoundFile)) AND NOT Mute
      then PlaySoundFile(dSoundFile);
     end;

    { Set timeout for the next row }
    SetTimerNextRow;
  end;
end;



procedure TMsgDispatcher.TimerTimer(Sender: TObject);                                              { Everytimne the time lapse I pickup and display the next message. When there are no Winapi.Messages, I stop the timer }
begin
 { Delete top message }
 if FMessages.Count> 0
 then FMessages.Delete(0);

 if FMessages.Count> 0
 then PlayTopMsg
 else FTimer.Enabled:= FALSE;

 FMainText.Font.Size:= 8;                                                                          { On Create, the font was set to 11. Now put the text back to normal }
end;



procedure TMsgDispatcher.ClickExecute(Sender: TObject);
begin
 FTimer.Enabled:= FALSE;
 TimerTimer(Sender);
end;



procedure TMsgDispatcher.setTime(Value: Integer);
begin
 if Value < 5 then
  begin
   MessageWarning('Interval is too small (minimum is 5ms).');
   EXIT;
  end;
 FTime:= Value;
end;







{--------------------------------------------------------------------------------------------------
   ANIMATION
--------------------------------------------------------------------------------------------------}
procedure TMsgDispatcher.StartAnimation;
begin
 FAnimate.Active:= FALSE;
 FAnimate.Active:= TRUE;
end;




procedure TMsgDispatcher.SetImageList(Value: TImageList);
begin
 FAnimate.Active:= FALSE;
 FAnimate.Images:= Value;

 if (Value<> NIL) then
  begin
   FAnimate.Width:= Value.Width;
   FMainText.Left:= FAnimate.Left+ FAnimate.Width+ 1;
  end
end;











procedure TMsgDispatcher.MuteExecute(Sender: TObject);
begin
 Mute:= NOT Mute;
end;




procedure Register;
begin
  RegisterComponents('LightSaber VCL', [TMsgDispatcher]);
end;



end.===========================================================================                    {

 TGIFImage(Animate.Picture.Graphic).PaintStart;
 (Animate.Picture.Graphic as TGIFImage).DrawOptions:= (Animate.Picture.Graphic as TGIFImage).DrawOptions+ [goAnimate];
 (Animate.Picture.Graphic as TGIFImage).DrawOptions:= (Animate.Picture.Graphic as TGIFImage).DrawOptions+ [goLoop];
 (Animate.Picture.Graphic as TGIFImage).DrawOptions:= (Animate.Picture.Graphic as TGIFImage).DrawOptions- [goLoop];
 Animate.Invalidate;
