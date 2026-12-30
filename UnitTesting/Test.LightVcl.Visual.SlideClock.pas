UNIT Test.LightVcl.Visual.SlideClock;

{=============================================================================================================
   2026.12.29
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   Unit tests for TSlideClock, the clock of a value transition.

   No timer and no message loop, except Start_RealTimer_StepsAndEndsTheSlide: a probe class opens the protected
   startAt and stepAt, so each test sets the clock by hand (milliseconds).
   The expected values are computed by hand from the ease-out rule 1 - (1 - Progress)^3, Progress = elapsed / 300 ms:
     150 ms -> Progress 0.5  -> 1 - 0.5^3  = 0.875
      75 ms -> Progress 0.25 -> 1 - 0.75^3 = 1 - 0.421875 = 0.578125
     300 ms or more -> the end: Eased 1, Running FALSE, the step handler runs one last time.
   A step after Stop (a late timer tick) must not reach the handler.
=============================================================================================================}

INTERFACE

USES
  WinApi.Windows, System.SysUtils, System.Classes,
  DUnitX.TestFramework,
  LightVcl.Visual.SlideClock;

TYPE
  { Opens the protected clock routines }
  TSlideProbe = class(TSlideClock)
  public
    procedure DoStartAt(NowMs: UInt64);
    procedure DoStepAt(NowMs: UInt64);
  end;

  [TestFixture]
  TTestSlideClock = class
  private
    FSlide: TSlideProbe;
    FSteps: Integer;              { How often the step handler ran }
    FSeenEased: Single;           { What the last step handler saw: a component draws inside the handler }
    FSeenRunning: Boolean;
    procedure onStep(Sender: TObject);
    procedure pumpUntil(CONST Done: TFunc<Boolean>; TimeoutMs: Cardinal);
  public
    [Setup]    procedure Setup;
    [TearDown] procedure TearDown;
    [Test] procedure New_IsNotRunning;
    [Test] procedure HalfTime_IsEasedOut;
    [Test] procedure FullTime_EndsAtOne;
    [Test] procedure PastTheEnd_EndsAtOne;
    [Test] procedure StepAfterStop_DoesNotReachTheHandler;
    [Test] procedure StepAfterTheEnd_DoesNotReachTheHandler;
    [Test] procedure StartDuringSlide_RestartsTheClock;
    [Test] procedure ClockBeforeStart_IsZero;
    [Test] procedure OtherDuration;
    [Test] procedure Start_RealTimer_StepsAndEndsTheSlide;
    [Test] procedure Stop_SwitchesTheTimerOff;
  end;


IMPLEMENTATION

CONST
  EPS = 0.0001;


procedure TSlideProbe.DoStartAt(NowMs: UInt64);
begin
  startAt(NowMs);
end;


procedure TSlideProbe.DoStepAt(NowMs: UInt64);
begin
  stepAt(NowMs);
end;


procedure TTestSlideClock.onStep(Sender: TObject);
begin
  Inc(FSteps);
  FSeenEased  := (Sender as TSlideClock).Eased;
  FSeenRunning:= (Sender as TSlideClock).Running;
end;


procedure TTestSlideClock.Setup;
begin
  FSteps:= 0;
  FSlide:= TSlideProbe.Create(onStep);
end;


procedure TTestSlideClock.TearDown;
begin
  FreeAndNil(FSlide);
end;


procedure TTestSlideClock.New_IsNotRunning;
begin
  Assert.IsFalse(FSlide.Running, 'Running');
  FSlide.DoStepAt(5000);
  Assert.AreEqual(0, FSteps, 'a step before any start does not reach the handler');
end;


procedure TTestSlideClock.HalfTime_IsEasedOut;
begin
  FSlide.DoStartAt(1000);
  FSlide.DoStepAt(1150);
  Assert.AreEqual(Double(0.875), Double(FSlide.Eased), EPS, 'Eased at 150 ms');
  Assert.AreEqual(Double(0.875), Double(FSeenEased), EPS, 'the handler sees the new value');
  Assert.IsTrue(FSlide.Running, 'still running at 150 ms');
  Assert.AreEqual(1, FSteps, 'handler calls');
end;


procedure TTestSlideClock.FullTime_EndsAtOne;
begin
  FSlide.DoStartAt(1000);
  FSlide.DoStepAt(1300);
  Assert.AreEqual(Double(1), Double(FSlide.Eased), EPS, 'Eased at 300 ms');
  Assert.IsFalse(FSlide.Running, 'ended at 300 ms');
  Assert.AreEqual(1, FSteps, 'the last step reaches the handler');
  Assert.IsTrue(FSeenEased = 1, 'the last step sees exactly 1');
  Assert.IsFalse(FSeenRunning, 'the last step sees the end');
end;


procedure TTestSlideClock.PastTheEnd_EndsAtOne;
begin
  FSlide.DoStartAt(1000);
  FSlide.DoStepAt(1900);
  Assert.AreEqual(Double(1), Double(FSlide.Eased), EPS, 'Eased at 900 ms');
  Assert.IsFalse(FSlide.Running, 'ended');
end;


procedure TTestSlideClock.StepAfterStop_DoesNotReachTheHandler;
begin
  FSlide.DoStartAt(1000);
  FSlide.DoStepAt(1150);
  FSlide.Stop;
  Assert.IsFalse(FSlide.Running, 'Stop ends the slide');
  FSlide.DoStepAt(1200);
  Assert.AreEqual(1, FSteps, 'the step after Stop is ignored');
end;


procedure TTestSlideClock.StepAfterTheEnd_DoesNotReachTheHandler;
begin
  FSlide.DoStartAt(1000);
  FSlide.DoStepAt(1300);
  FSlide.DoStepAt(1316);
  Assert.AreEqual(1, FSteps, 'a late tick after the end is ignored');
end;


procedure TTestSlideClock.StartDuringSlide_RestartsTheClock;
begin
  FSlide.DoStartAt(1000);
  FSlide.DoStepAt(1150);
  FSlide.DoStartAt(2000);
  Assert.AreEqual(Double(0), Double(FSlide.Eased), EPS, 'Eased right after the new start');
  FSlide.DoStepAt(2075);
  Assert.AreEqual(Double(0.578125), Double(FSlide.Eased), EPS, 'Eased 75 ms after the new start');
  Assert.IsTrue(FSlide.Running, 'running');
end;


procedure TTestSlideClock.ClockBeforeStart_IsZero;
begin
  FSlide.DoStartAt(1000);
  FSlide.DoStepAt(900);
  Assert.AreEqual(Double(0), Double(FSlide.Eased), EPS, 'a clock earlier than the start');
  Assert.IsTrue(FSlide.Running, 'running');
end;


{ 1000 ms: half of it is 500 ms, where the default of 300 ms has ended long ago }
procedure TTestSlideClock.OtherDuration;
VAR Slow: TSlideProbe;
begin
  Slow:= TSlideProbe.Create(onStep, 1000);
  try
    Slow.DoStartAt(1000);
    Slow.DoStepAt(1500);
    Assert.AreEqual(Double(0.875), Double(Slow.Eased), EPS, 'Eased at 500 ms');
    Assert.IsTrue(Slow.Running, 'still running at 500 ms');
    Slow.DoStepAt(2000);
    Assert.IsFalse(Slow.Running, 'ended at 1000 ms');
  finally
    FreeAndNil(Slow);
  end;
end;


{ The timer sends WM_TIMER to its own window, so a test with the real timer dispatches the messages of this thread itself }
procedure TTestSlideClock.pumpUntil(CONST Done: TFunc<Boolean>; TimeoutMs: Cardinal);
VAR
  Deadline: UInt64;
  Msg: TMsg;
begin
  Deadline:= TThread.GetTickCount64 + TimeoutMs;
  while NOT Done() AND (TThread.GetTickCount64 < Deadline) do
   begin
    while PeekMessage(Msg, 0, 0, 0, PM_REMOVE) do
     begin
      TranslateMessage(Msg);
      DispatchMessage(Msg);
     end;
    Sleep(5);
   end;
end;


{ Start must create, wire and enable the timer, and the slide must end by itself. One second, so that a busy PC still gives more than one step. }
procedure TTestSlideClock.Start_RealTimer_StepsAndEndsTheSlide;
CONST
  TIMEOUT_MS = 5000;
begin
  FreeAndNil(FSlide);
  FSlide:= TSlideProbe.Create(onStep, 1000);
  FSlide.Start;
  Assert.IsTrue(FSlide.Running, 'running after Start');
  pumpUntil(function: Boolean begin Result:= NOT FSlide.Running end, TIMEOUT_MS);
  Assert.IsFalse(FSlide.Running, 'the timer ended the slide within ' + IntToStr(TIMEOUT_MS) + ' ms');
  Assert.IsTrue(FSteps >= 2, 'the timer stepped the slide more than once (steps: ' + IntToStr(FSteps) + ')');
  Assert.AreEqual(Double(1), Double(FSlide.Eased), EPS, 'Eased at the end');
end;


{ startAt makes the slide run again without the timer, so a timer that is still on would step it }
procedure TTestSlideClock.Stop_SwitchesTheTimerOff;
begin
  FSlide.Start;
  pumpUntil(function: Boolean begin Result:= FSteps > 0 end, 2000);
  Assert.IsTrue(FSteps > 0, 'the timer was on');
  FSlide.Stop;
  FSlide.DoStartAt(TThread.GetTickCount64);
  FSteps:= 0;
  pumpUntil(function: Boolean begin Result:= FSteps > 0 end, 150);
  Assert.AreEqual(0, FSteps, 'steps after Stop');
end;


INITIALIZATION
  TDUnitX.RegisterTestFixture(TTestSlideClock);

end.
