UNIT LightVcl.Visual.SlideClock;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
   Github.com/GabrielOnDelphi/Delphi-LightSaber/blob/main/System/Copyright.txt
--------------------------------------------------------------------------------------------------------------
   TSlideClock - the clock of a value transition (ease-out, 300 ms by default), for a component that moves from one value to another.
   The component that uses it keeps its own start, target and shown values.
   On every step it reads Eased (0..1) and draws Start + (Target - Start) * Eased.
   Eased is exactly 1 on the last step, and Running is FALSE then.

   Timer: one TTimer, created at the first Start, so a component that never slides (in the IDE designer, or a value that never changes) owns no timer window.
   The timer is enabled only during a slide.

   A late tick is ignored: KillTimer does not remove a WM_TIMER that is already in the queue, and TTimer.Timer (Vcl.ExtCtrls.pas) calls OnTimer without testing Enabled.
   So after Stop, a tick may still arrive; stepAt tests Running and does nothing then.
   A component can therefore free or resize its arrays after Stop.

   Tests: UnitTesting\Test.LightVcl.Visual.SlideClock.pas (through the protected startAt and stepAt, no timer).
=============================================================================================================}

INTERFACE

USES
  System.SysUtils, System.Classes, Vcl.ExtCtrls;

TYPE
  TSlideClock = class
  private
    FOnStep: TNotifyEvent;
    FTimer: TTimer;           { NIL until the first Start }
    FStartMs: UInt64;         { The clock when the current slide started }
    FDurationMs: Cardinal;
    FRunning: Boolean;
    FEased: Single;
    procedure timerTick(Sender: TObject);
  protected
    procedure startAt(NowMs: UInt64);   { Start without the timer: the clock is NowMs }
    procedure stepAt(NowMs: UInt64);    { One step at the clock NowMs. Does nothing when no slide runs. }
  public
    constructor Create(const AOnStep: TNotifyEvent; ADurationMs: Cardinal = 300);   { AOnStep runs on every step, the last one included }
    destructor Destroy; override;
    procedure Start;          { Starts the slide, or starts it again from Eased = 0 during a slide }
    procedure Stop;           { Ends the slide at once; OnStep is not called }
    property Running: Boolean read FRunning;
    property Eased: Single read FEased;   { The eased part of the slide, 0..1 }
  end;


IMPLEMENTATION

USES
  LightCore.Math;

CONST
  SLIDE_TICK_MS = 15;           { 64 frames per second. The clock of WM_TIMER moves in steps of 15.6 ms: with 16 every second step is lost, and only 32 are left. }


constructor TSlideClock.Create(const AOnStep: TNotifyEvent; ADurationMs: Cardinal = 300);
begin
  Assert(Assigned(AOnStep), 'TSlideClock.Create: no step handler');
  Assert(ADurationMs > 0, 'TSlideClock.Create: no duration');
  inherited Create;
  FOnStep    := AOnStep;
  FDurationMs:= ADurationMs;
end;


destructor TSlideClock.Destroy;
begin
  FreeAndNil(FTimer);   { TTimer.Destroy kills the Windows timer, so no tick reaches a freed component }
  inherited;
end;


{ The timer first: Enabled:= TRUE raises EOutOfResources when SetTimer fails (TTimer.UpdateTimer, Vcl.ExtCtrls.pas),
  and a slide marked Running with no timer behind it would never end.
  No tick can run between these lines.
  TTimer.SetEnabled stores Enabled = TRUE BEFORE SetTimer fails,
  so a later Enabled:= TRUE would do nothing and leave no timer.
  The except branch sets Enabled back to FALSE, so the next Start calls SetTimer again. }
procedure TSlideClock.Start;
begin
  if FTimer = NIL then
   begin
    FTimer:= TTimer.Create(NIL);
    FTimer.Enabled := FALSE;
    FTimer.Interval:= SLIDE_TICK_MS;
    FTimer.OnTimer := timerTick;
   end;

  try
    FTimer.Enabled:= TRUE;
  except
    on EOutOfResources do     { The only exception TTimer.UpdateTimer raises (Vcl.ExtCtrls.pas). Not logged here: only the caller knows whether the slide matters. }
     begin
      FTimer.Enabled:= FALSE;   { No SetTimer call here (Enabled is FALSE), so this line cannot raise }
      raise;
     end;
  end;

  startAt(TThread.GetTickCount64);
end;


procedure TSlideClock.startAt(NowMs: UInt64);
begin
  FStartMs:= NowMs;
  FEased  := 0;
  FRunning:= TRUE;
end;


procedure TSlideClock.Stop;
begin
  FRunning:= FALSE;
  if FTimer <> NIL
  then FTimer.Enabled:= FALSE;
end;


procedure TSlideClock.timerTick(Sender: TObject);
begin
  stepAt(TThread.GetTickCount64);
end;


procedure TSlideClock.stepAt(NowMs: UInt64);
VAR Progress: Single;
begin
  if NOT FRunning then EXIT;   { A late tick: see the unit header }

  if NowMs <= FStartMs
  then Progress:= 0            { Also keeps the UInt64 subtraction below from going negative }
  else Progress:= (NowMs - FStartMs) / FDurationMs;

  if Progress >= 1 then
   begin
    Stop;
    FEased:= 1;
   end
  else
    FEased:= EaseOutCubic(Progress);

  FOnStep(Self);
end;


end.
