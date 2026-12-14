UNIT Test.SimpleTimer;

{=====================================================
   GabrielMoraru.com

   DUnitX tests for SimpleTimer.pas (TSimpleTimer).

   KillTimer does not remove a WM_TIMER that is already in the queue
   ("The KillTimer function does not remove WM_TIMER messages already posted to the message queue.",
   https://learn.microsoft.com/en-us/windows/win32/api/winuser/nf-winuser-killtimer).
   So a timer freed while its WM_TIMER waits must not be called (T152).
=====================================================}

INTERFACE

USES
  Winapi.Windows, Winapi.Messages,
  System.SysUtils, System.Classes,
  DUnitX.TestFramework,
  SimpleTimer;

TYPE
  { Keeps its memory after Free, so the old code reads intact fields and calls OnTimer (a counted call),
    instead of reading freed memory (undefined: an access violation or a silent pass). }
  TMemoryHoldingTimer = class(TSimpleTimer)
  private
    class var HeldMemory: Pointer;
  public
    procedure FreeInstance; override;
    class procedure ReleaseHeldMemory;
  end;

  [TestFixture]
  TTestSimpleTimer = class
  private
    FTickCount: Integer;
    procedure TimerTick(Sender: TObject);
    function CaptureTick(Timer: TSimpleTimer; out Msg: TMsg): Boolean;
  public
    [Test]
    procedure Test_QueuedTickOfFreedTimer_IsIgnored;
    [Test]
    procedure Test_QueuedTickOfStoppedTimer_IsIgnored;
  end;

IMPLEMENTATION


procedure TMemoryHoldingTimer.FreeInstance;
begin
  CleanupInstance;
  HeldMemory:= Pointer(Self);   // Not freed here: ReleaseHeldMemory frees it at the end of the test
end;


class procedure TMemoryHoldingTimer.ReleaseHeldMemory;
begin
  if HeldMemory <> NIL then
    begin
      FreeMem(HeldMemory);
      HeldMemory:= NIL;
    end;
end;


procedure TTestSimpleTimer.TimerTick(Sender: TObject);
begin
  Inc(FTickCount);
end;


{ Enables the timer and takes WM_TIMER messages out of the queue until one of them reaches it (the counter proves it).
  Returns that message in Msg, already dispatched once: the positive control. }
function TTestSimpleTimer.CaptureTick(Timer: TSimpleTimer; out Msg: TMsg): Boolean;
var
  Attempt: Integer;
begin
  FTickCount:= 0;
  Timer.Enabled:= TRUE;
  for Attempt:= 1 to 20 do
    begin
      Sleep(30);
      if PeekMessage(Msg, 0, WM_TIMER, WM_TIMER, PM_REMOVE) then
        begin
          DispatchMessage(Msg);
          if FTickCount > 0 then EXIT(TRUE);
        end;
    end;
  Result:= FALSE;
end;


{ Captures a real WM_TIMER of timer A, dispatches it once while A lives (positive control),
  frees A, then dispatches the same message again: the stale tick must not reach A. }
procedure TTestSimpleTimer.Test_QueuedTickOfFreedTimer_IsIgnored;
var
  TimerA: TMemoryHoldingTimer;
  KeepAlive: TSimpleTimer;
  Msg: TMsg;
begin
  KeepAlive:= TSimpleTimer.Create;     // Never enabled. Keeps the shared hidden window alive after A is freed
  try
    TimerA:= TMemoryHoldingTimer.CreateEx(10, TimerTick);
    try
      CaptureTick(TimerA, Msg);
      Assert.AreEqual(1, FTickCount, 'Positive control: no WM_TIMER of the live timer was captured');
    finally
      FreeAndNil(TimerA);              // KillTimer. The captured Msg now stands for a tick still in the queue
    end;

    DispatchMessage(Msg);              // The stale tick
    Assert.AreEqual(1, FTickCount, 'A queued WM_TIMER called the OnTimer of a freed timer');
  finally
    FreeAndNil(KeepAlive);
    TMemoryHoldingTimer.ReleaseHeldMemory;
  end;
end;


{ A timer stopped with Enabled:= FALSE must not tick again from a WM_TIMER still in the queue.
  Real harm: TCoolTrayIcon.CycleTimerProc would load the next icon-list frame after CycleIcons:= FALSE,
  over the text icon that TTextTrayIcon.Draw just drew. }
procedure TTestSimpleTimer.Test_QueuedTickOfStoppedTimer_IsIgnored;
var
  Timer: TSimpleTimer;
  Msg: TMsg;
begin
  Timer:= TSimpleTimer.CreateEx(10, TimerTick);
  try
    CaptureTick(Timer, Msg);
    Assert.AreEqual(1, FTickCount, 'Positive control: no WM_TIMER of the live timer was captured');

    Timer.Enabled:= FALSE;             // KillTimer. The captured Msg now stands for a tick still in the queue
    DispatchMessage(Msg);              // The stale tick
    Assert.AreEqual(1, FTickCount, 'A queued WM_TIMER called the OnTimer of a stopped timer');
  finally
    FreeAndNil(Timer);
  end;
end;


initialization
  TDUnitX.RegisterTestFixture(TTestSimpleTimer);

end.
